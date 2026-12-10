export { ARSClient, MOCK_PK_NAMESPACE };
import { logger } from "#lib/logger.mjs";
import * as cmn from "#lib/common.mjs";
import * as fs from "node:fs";
import { v5 as uuidv5, validate as is_uuid } from "uuid";

const MOCK_PK_NAMESPACE = "6f1c2b4e-8d3a-4f5b-9c7e-2a1d0b3e4f5c";

/* The mock data is read from disk when a message is asked for, never held in memory: startup only
 * records where each message's file is. A data set's results run to hundreds of MB, so preloading
 * them put a ceiling on how many pks the mock could serve. The cost moved to the request: every
 * status or result fetch now reads and parses the files it needs, which is also closer to what the
 * real client does (it fetches and parses each message from the ARS). */
class ARSClient {
  constructor(base_path) {
    // pk -> message name ("trace", "results") -> { file, nested }
    this.files = {};
    this.query_pks = new Map();
    this._index_files_from([base_path]);
    for (const [name, pk] of this.query_pks) {
      if (name !== pk) logger.info(`[mock ARS] query ${name} is served as pk ${pk}`);
    }
  }

  mock_queries() {
    return [...this.query_pks.values()].map((pk) => {
      const trace = this.files[pk]?.trace;
      const query_graph = trace === undefined ? null : JSON.parse(fs.readFileSync(trace.file)).query_graph;
      return { pk, query_graph: query_graph ?? null };
    });
  }

  _index_files_from(path) {
    if (fs.statSync(path.join("/")).isDirectory()) {
      const files = fs.readdirSync(path.join("/"));
      for (const file of files) {
        this._index_files_from(path.concat(file));
      }
    } else {
      const file_name_parts = path.at(-1).split(".");
      const extension = file_name_parts.at(-1);
      if (extension !== "json") return;
      const name = path.at(-2);
      const pk = is_uuid(name) ? name : uuidv5(name, MOCK_PK_NAMESPACE);
      if (path.length === 3) this.query_pks.set(name, pk);
      if (this.files[pk] === undefined) {
        this.files[pk] = {};
      }
      const key = file_name_parts.at(0);
      // A merged version's results file (one level down) is the ARS's own response to a message
      // fetch, so the message is inside it; a top-level file is the message itself.
      this.files[pk][key] = { file: path.join("/"), nested: path.length > 3 };
    }
  }

  /* Reads one message off disk. Resolves to [meta, message] like the real client's fetch, with
   * the read and parse times where the real one reports its fetch and parse times. A message
   * with no file is undefined, as it was when the data was preloaded. */
  async _read_message(pk, key) {
    const meta = {
      fetch_ms: 0,
      parse_ms: 0,
      status: "done",
      headers: ""
    };
    const entry = this.files[pk]?.[key];
    if (entry === undefined) return [meta, undefined];
    let start_time = new Date();
    const raw = await fs.promises.readFile(entry.file);
    meta.fetch_ms = new Date() - start_time;
    start_time = new Date();
    let message = JSON.parse(raw);
    if (entry.nested && key === "results") message = message.fields.data;
    meta.parse_ms = new Date() - start_time;
    return [meta, message];
  }


  async postQuery(query) {
    throw new Error("Not implemented");
  }

  async retainQuery(pkey) {
    logger.info(`[mock ARS] retainQuery ${pkey}`);
    return { pk: pkey, status: "retained" };
  }

  async getQueryStatus(pkey, filters) {
    return this._collectMergedResults(pkey);
  }

  async getQueryResults(pkey, filters) {
    return this._collectMergedResults(pkey, true);
  }

  async subscribeQueries(pkeys) {
    throw new Error("Not implemented");
  }

  async subscribeQuery(pkey) {
    throw new Error("Not implemented");
  }

  async unsubscribeQueries(pkeys) {
    throw new Error("Not implemented");
  }

  async unsubscribeQuery(pkey) {
    throw new Error("Not implemented");
  }

  async _fetchMessage(uuid, doTrace=false, compress=false) {
    return this._read_message(uuid, doTrace ? "trace" : "results");
  }

  async _collectMergedResults(pkey, fetchCompleted=false) {
    const ltype = fetchCompleted ? 'query-result' : 'query-status';
    if (this.files[pkey] === undefined) {
      logger.warn({ltype: ltype, pk: pkey}, '[mock ARS] no data for pk; reporting it as complete with no results');
      return {
        pk: pkey,
        completed: [],
        running: [],
        errored: [],
        meta: { fetch_ms: 0, parse_ms: 0, status: "done", headers: "", timestamp: new Date().toISOString() }
      };
    }

    // Get the top level message from the ARS. This contains the list of currently
    // merged PKs.
    const [meta, arsResp] = await this._fetchMessage(pkey, true);
    meta.timestamp = arsResp.timestamp || null;

    /* Special case: if the ARS starts queuing requests, it will return status: running
     * and an empty children array. Catch this special case and exit early.
     */
    if (arsResp.children.length === 0 && arsResp.status === "Running") {
      logger.warn({ltype: ltype, pk: pkey}, 'Queuing')
      return {
        meta: meta,
        pk: pkey,
        queuing: true,
        completed: [],
        running: [],
        errored: []
      };
    }

    let mergedVersionsList = arsResp.merged_versions_list ?? null;
    if (!mergedVersionsList || mergedVersionsList === "None") {
      mergedVersionsList = [];
    } else if (typeof mergedVersionsList === 'string') {
      // Currently in the trace=y response, ARS incorrectly encodes MVL as a string instead of an actual array
      mergedVersionsList = JSON.parse(mergedVersionsList.replace(/'/g, '"'));
    }

    let completed = [];
    let running = [];
    let errored = [];
    let n_mv_incomplete = 0;
    let n_mv_complete = 0;
    let first_complete_mv_idx = null;
    let fetch_completed_meta = null;

    if (cmn.is_array(mergedVersionsList) && mergedVersionsList.length > 0) {
      // Fetch all the merged version statuses to get the most recent version
      // that is also complete.
      mergedVersionsList.reverse(); // First element should be the most recent
      const statusPromises = mergedVersionsList.map((mergedEntry) => {
        const [uuid, agent] = mergedEntry;
        return this._fetchMessage(uuid, true);
      });

      await Promise.allSettled(statusPromises).then((promises) => {
        for (let i = 0; i < promises.length; i++) {
          const promise = promises[i];
          if (promise.status !== 'fulfilled') {
            logger.warn(promise, `Unexpected rejection when fetching message`);
            continue;
          }
          const message = promise.value[1]; // We do not care about status metadata
          logger.debug(message, 'this is the promise value');
          const status = {
            agent: mergedVersionsList[i][1],
            uuid: message.message,
            status: message.status
          };

          // We have to inject the status codes because we expect them but the ARS does not
          // provide them
          if (message.status === 'Done' ||
              (message.status === 'Error' && message.code === 444)) {
            if (message.code === 444) {
              logger.warn(message, 'An unfatal error with annotation occured upstream');
            }
            status.code = 200;
            completed.push(status);
            n_mv_complete += 1;
            if (first_complete_mv_idx === null) {
              first_complete_mv_idx = i;
            }
            logger.debug(status, 'donezo');
          } else if (message.status === 'Running') {
            status.code = 202;
            n_mv_incomplete += 1;
            running.push(status);
            logger.debug(status, 'a runner');
          } else {
            status.code = 500;
            n_mv_incomplete += 1;
            errored.push(status);
            logger.debug(status, 'i am error');
          }
        }
      });

      const mostRecentCompleted = completed[0] || null;
      const pastCompleted = completed.slice(1,);
      if (fetchCompleted && mostRecentCompleted !== null) {
        // Finally get the actual result of the most recent complete merged version
        const [meta, results] = await this._fetchMessage(mostRecentCompleted.uuid, false, true);
        mostRecentCompleted.data = results;
        mostRecentCompleted.meta = meta;
        fetch_completed_meta = meta;
      }

      // Bookkeeping so the FE can keep track of which ARAs have completed
      completed = pastCompleted.map((versionStatus) => {
        return {
          uuid: versionStatus.uuid,
          agent: versionStatus.agent,
          data: []
        };
      });

      if (mostRecentCompleted !== null) {
        completed.unshift(mostRecentCompleted);
      }
    }

    logger.info({
      ltype: ltype,
      pk: pkey,
      status: arsResp.status,
      code: arsResp.code,
      merged_versions_list: mergedVersionsList,
      first_complete_mv_idx: first_complete_mv_idx,
      n_mv_complete: n_mv_complete,
      n_mv_incomplete: n_mv_incomplete,
      ...this._summarizeChildren(arsResp, /^ara-/),
      ars_metadata: meta,
      fetch_result: fetchCompleted,
      ars_fetch_result_metadata: fetch_completed_meta
    }, `${ltype} ${pkey} ${arsResp.status} with ${n_mv_complete} merge(s) available`);

    return {
      pk: pkey,
      completed: completed,
      running: running,
      errored: errored,
      meta: meta
    };
  }

  _summarizeChildren(traceResponse, regex) {

    // Catch queuing here

    // Filter children based on the regex match for actor.agent
    const filteredChildren = traceResponse.children.filter(child =>
      regex.test(child.actor.agent)
    );

    // Helper functions to classify children
    const isComplete = child => child.status === "Done";
    const isRunning = child => child.status === "Running";
    const isErrored = child => /^4\d\d|^5\d\d/.test(child.code);

    // Aggregate the data
    const nComplete = filteredChildren.filter(isComplete).length;
    const nRunning = filteredChildren.filter(isRunning).length;
    const nErrored = filteredChildren.filter(isErrored).length;

    // Construct arrays for each status
    const complete = filteredChildren
      .filter(isComplete)
      .map(child => ({
        uuid: child.message, // maybe remove this?
        ara: child.actor.agent,
        result_count: child.result_count ?? null,
      }));

    const running = filteredChildren
      .filter(isRunning)
      .map(child => child.actor.agent);

    const errored = filteredChildren
      .filter(isErrored)
      .map(child => child.actor.agent);

    // Return the summarized object
    return {
      n_ara_complete: nComplete,
      n_ara_running: nRunning,
      n_ara_errored: nErrored,
      ara_complete: complete,
      ara_running: running,
      ara_errored: errored
    };
  }
}
