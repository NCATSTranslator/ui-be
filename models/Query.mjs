export { Query, QueryMetadata, gen_user_query, QUERY_REQUEST_MAX_BYTES, _approximate_count };

import * as cmn from '../lib/common.mjs';

const QUERY_REQUEST_MAX_BYTES = 16 * 1024;

class Query {
  constructor({
    id = null,
    pk,
    status = cmn.QUERY_STATUS.RUNNING,
    time_created = new Date(),
    time_updated = new Date(),
    deleted = false,
    metadata = new QueryMetadata(null)
  } = {}) {
    if (!pk) {
      throw new Error('PK is required');
    }
    this.id = id;
    this.pk = pk;
    this.status = status;
    this.time_created = time_created;
    this.time_updated = time_updated;
    this.deleted = deleted;
    this.metadata = metadata;
  }

  setAras(aras) {
    this.metadata.aras = aras;
    this.time_updated = new Date();
    return this;
  }

  setStatus(status) {
    this.status = status;
    this.time_updated = new Date();
    return this;
  }

  setStatistics(statistics) {
    this.metadata.stats.result_count = statistics.result_count;
    this.metadata.stats.aux_graph_count = statistics.aux_graph_count;
    this.time_updated = new Date();
    return this;
  }

  delete() {
    this.deleted = true;
    this.time_updated = new Date();
    return this;
  }
}

class QueryMetadata {
  constructor(query, aras = []) {
    this.query = query;
    this.aras = aras;
    this.stats = new QueryStatistics();
  }
}

class QueryStatistics {
  constructor() {
    this.result_count = null;
    this.aux_graph_count = null;
  }
}

class UserQuery {
  constructor(kwargs) {
    const {
      sid,
      status,
      pk,
      aras,
      query,
      title,
      statistics,
      time_created,
      time_updated,
      time_viewed,
      deleted
    } = kwargs;
    const is_invalid = !sid
      || !status
      || !pk
      || aras === undefined
      || deleted === undefined;
    if (is_invalid) throw Error(`Invalid data when trying to construct UserQuery: ${JSON.stringify(kwargs)}`);
    this.sid = sid;
    this.status = status;
    this.data = {
      qid: pk,
      aras: aras,
      title: title,
      statistics: statistics || new QueryStatistics(),
      query: query,
      bookmark_ids: [],
      note_count: 0,
      time_created: time_created,
      time_updated: time_updated,
      time_viewed: time_viewed,
      deleted: deleted
    }
  }

  push_bookmark(bid) {
    this.data.bookmark_ids.push(bid);
  }

  add_note() {
    this.data.note_count += 1;
  }
}

function gen_user_query(uq_data) {
  let status = null;
  let aras = null;
  if (uq_data.status && uq_data.metadata.aras ) {
    status = uq_data.status;
    aras = uq_data.metadata.aras;
  } else if (uq_data.status === undefined) {
    status = cmn.QUERY_STATUS.RUNNING;
    aras = [];
  } else {
    throw new Error(`Could not generate UserQuery from given data: ${JSON.stringify(uq_data)}`);
  }
  return new UserQuery({
    sid: uq_data.sid,
    status: status,
    pk: uq_data.pk,
    aras: aras,
    query: uq_data.data.description,
    title: uq_data.data.title ?? null,
    statistics: {
      result_count: _approximate_count(uq_data.metadata?.stats?.result_count, 'Results'),
      aux_graph_count: _approximate_count(uq_data.metadata?.stats?.aux_graph_count, 'Paths')
    },
    time_viewed: uq_data.data.last_seen ?? null,
    time_created: uq_data.time_created,
    time_updated: uq_data.time_updated,
    deleted: uq_data.deleted
  });
}

function _approximate_count(count, postfix) {
  if (cmn.is_missing(count)) return null;
  if (count === 0) return `No ${postfix}`;
  if (count < 10) return `1+ ${postfix}`;
  if (count < 50) return `10+ ${postfix}`;
  return `${Math.floor(count / 50) * 50}+ ${postfix}`;
}
