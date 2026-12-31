import { createHarness } from "#test/lib/api-harness.mjs";
import { empty_tables, read_log_lines, run_cron_script, start_scratch_database } from "#test/lib/e2e-harness.mjs";

const { check, fail, finish } = createHarness();

const cases = [
  {
    name: "an unowned query created 31 days ago is deleted",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "complete",
        days_since_creation: 31,
        days_since_update: 31,
        owner_ids: []
      }
    ],
    saved_data: [],
    query_views: [],
    working_views: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_purged", delete_count: 1 }], stderr: "" },
      queries: [],
      saved_data: [],
      query_views: [],
      working_views: []
    }
  },
  {
    name: "an unowned query created 29 days ago is kept",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "complete",
        days_since_creation: 29,
        days_since_update: 29,
        owner_ids: []
      }
    ],
    saved_data: [],
    query_views: [],
    working_views: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_purged", delete_count: 0 }], stderr: "" },
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "complete",
          owner_ids: []
        }
      ],
      saved_data: [],
      query_views: [],
      working_views: []
    }
  },
  {
    name: "a query created 31 days ago that one user owns is kept",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "complete",
        days_since_creation: 31,
        days_since_update: 31,
        owner_ids: ["aaaaaaaa-0000-4000-8000-000000000001"]
      }
    ],
    saved_data: [],
    query_views: [],
    working_views: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_purged", delete_count: 0 }], stderr: "" },
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "complete",
          owner_ids: ["aaaaaaaa-0000-4000-8000-000000000001"]
        }
      ],
      saved_data: [],
      query_views: [],
      working_views: []
    }
  },
  {
    name: "a query created 31 days ago that two users own is kept",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "complete",
        days_since_creation: 31,
        days_since_update: 31,
        owner_ids: ["aaaaaaaa-0000-4000-8000-000000000001", "aaaaaaaa-0000-4000-8000-000000000002"]
      }
    ],
    saved_data: [],
    query_views: [],
    working_views: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_purged", delete_count: 0 }], stderr: "" },
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "complete",
          owner_ids: ["aaaaaaaa-0000-4000-8000-000000000001", "aaaaaaaa-0000-4000-8000-000000000002"]
        }
      ],
      saved_data: [],
      query_views: [],
      working_views: []
    }
  },
  {
    name: "only the old unowned query is deleted from a mix of queries",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "complete",
        days_since_creation: 31,
        days_since_update: 31,
        owner_ids: []
      },
      {
        pk: "00000000-0000-4000-8000-000000000002",
        status: "complete",
        days_since_creation: 29,
        days_since_update: 29,
        owner_ids: []
      },
      {
        pk: "00000000-0000-4000-8000-000000000003",
        status: "complete",
        days_since_creation: 31,
        days_since_update: 31,
        owner_ids: ["aaaaaaaa-0000-4000-8000-000000000001"]
      }
    ],
    saved_data: [],
    query_views: [],
    working_views: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_purged", delete_count: 1 }], stderr: "" },
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000002",
          status: "complete",
          owner_ids: []
        },
        {
          pk: "00000000-0000-4000-8000-000000000003",
          status: "complete",
          owner_ids: ["aaaaaaaa-0000-4000-8000-000000000001"]
        }
      ],
      saved_data: [],
      query_views: [],
      working_views: []
    }
  },
  {
    name: "old unowned queries are deleted whatever their status",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        days_since_creation: 31,
        days_since_update: 31,
        owner_ids: []
      },
      {
        pk: "00000000-0000-4000-8000-000000000002",
        status: "complete",
        days_since_creation: 31,
        days_since_update: 31,
        owner_ids: []
      },
      {
        pk: "00000000-0000-4000-8000-000000000003",
        status: "error",
        days_since_creation: 31,
        days_since_update: 31,
        owner_ids: []
      },
      {
        pk: "00000000-0000-4000-8000-000000000004",
        status: "expired",
        days_since_creation: 31,
        days_since_update: 31,
        owner_ids: []
      }
    ],
    saved_data: [],
    query_views: [],
    working_views: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_purged", delete_count: 4 }], stderr: "" },
      queries: [],
      saved_data: [],
      query_views: [],
      working_views: []
    }
  },
  {
    name: "an unowned query created 31 days ago is deleted even if it was updated today",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "complete",
        days_since_creation: 31,
        days_since_update: 0,
        owner_ids: []
      }
    ],
    saved_data: [],
    query_views: [],
    working_views: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_purged", delete_count: 1 }], stderr: "" },
      queries: [],
      saved_data: [],
      query_views: [],
      working_views: []
    }
  },
  {
    name: "a run with no queries reports that nothing was deleted",
    queries: [],
    saved_data: [],
    query_views: [],
    working_views: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_purged", delete_count: 0 }], stderr: "" },
      queries: [],
      saved_data: [],
      query_views: [],
      working_views: []
    }
  },
  {
    name: "an old owned query is kept along with its saved data",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "complete",
        days_since_creation: 31,
        days_since_update: 31,
        owner_ids: ["aaaaaaaa-0000-4000-8000-000000000001"]
      }
    ],
    saved_data: [
      {
        user_id: "aaaaaaaa-0000-4000-8000-000000000001",
        ars_pkey: "00000000-0000-4000-8000-000000000001",
        is_deleted: false
      }
    ],
    query_views: [],
    working_views: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_purged", delete_count: 0 }], stderr: "" },
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "complete",
          owner_ids: ["aaaaaaaa-0000-4000-8000-000000000001"]
        }
      ],
      saved_data: [
        {
          user_id: "aaaaaaaa-0000-4000-8000-000000000001",
          ars_pkey: "00000000-0000-4000-8000-000000000001",
          is_deleted: false
        }
      ],
      query_views: [],
      working_views: []
    }
  },
  {
    name: "an old owned query whose saved data is marked deleted is kept",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "complete",
        days_since_creation: 31,
        days_since_update: 31,
        owner_ids: ["aaaaaaaa-0000-4000-8000-000000000001"]
      }
    ],
    saved_data: [
      {
        user_id: "aaaaaaaa-0000-4000-8000-000000000001",
        ars_pkey: "00000000-0000-4000-8000-000000000001",
        is_deleted: true
      }
    ],
    query_views: [],
    working_views: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_purged", delete_count: 0 }], stderr: "" },
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "complete",
          owner_ids: ["aaaaaaaa-0000-4000-8000-000000000001"]
        }
      ],
      saved_data: [
        {
          user_id: "aaaaaaaa-0000-4000-8000-000000000001",
          ars_pkey: "00000000-0000-4000-8000-000000000001",
          is_deleted: true
        }
      ],
      query_views: [],
      working_views: []
    }
  },
  {
    name: "an old owned query is kept along with its view and its working view",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "complete",
        days_since_creation: 31,
        days_since_update: 31,
        owner_ids: ["aaaaaaaa-0000-4000-8000-000000000001"]
      }
    ],
    saved_data: [],
    query_views: [
      {
        user_id: "aaaaaaaa-0000-4000-8000-000000000001",
        pk: "00000000-0000-4000-8000-000000000001",
        is_deleted: false
      }
    ],
    working_views: [
      {
        user_id: "aaaaaaaa-0000-4000-8000-000000000001",
        pk: "00000000-0000-4000-8000-000000000001"
      }
    ],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_purged", delete_count: 0 }], stderr: "" },
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "complete",
          owner_ids: ["aaaaaaaa-0000-4000-8000-000000000001"]
        }
      ],
      saved_data: [],
      query_views: [
        {
          user_id: "aaaaaaaa-0000-4000-8000-000000000001",
          pk: "00000000-0000-4000-8000-000000000001",
          is_deleted: false
        }
      ],
      working_views: [
        {
          user_id: "aaaaaaaa-0000-4000-8000-000000000001",
          pk: "00000000-0000-4000-8000-000000000001"
        }
      ]
    }
  },
  {
    name: "an old owned query whose view is marked deleted is kept",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "complete",
        days_since_creation: 31,
        days_since_update: 31,
        owner_ids: ["aaaaaaaa-0000-4000-8000-000000000001"]
      }
    ],
    saved_data: [],
    query_views: [
      {
        user_id: "aaaaaaaa-0000-4000-8000-000000000001",
        pk: "00000000-0000-4000-8000-000000000001",
        is_deleted: true
      }
    ],
    working_views: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_purged", delete_count: 0 }], stderr: "" },
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "complete",
          owner_ids: ["aaaaaaaa-0000-4000-8000-000000000001"]
        }
      ],
      saved_data: [],
      query_views: [
        {
          user_id: "aaaaaaaa-0000-4000-8000-000000000001",
          pk: "00000000-0000-4000-8000-000000000001",
          is_deleted: true
        }
      ],
      working_views: []
    }
  },
  {
    name: "an old unowned query is deleted next to an old owned query with saved data and views",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "complete",
        days_since_creation: 31,
        days_since_update: 31,
        owner_ids: []
      },
      {
        pk: "00000000-0000-4000-8000-000000000002",
        status: "complete",
        days_since_creation: 31,
        days_since_update: 31,
        owner_ids: ["aaaaaaaa-0000-4000-8000-000000000001"]
      }
    ],
    saved_data: [
      {
        user_id: "aaaaaaaa-0000-4000-8000-000000000001",
        ars_pkey: "00000000-0000-4000-8000-000000000002",
        is_deleted: false
      }
    ],
    query_views: [
      {
        user_id: "aaaaaaaa-0000-4000-8000-000000000001",
        pk: "00000000-0000-4000-8000-000000000002",
        is_deleted: false
      }
    ],
    working_views: [
      {
        user_id: "aaaaaaaa-0000-4000-8000-000000000001",
        pk: "00000000-0000-4000-8000-000000000002"
      }
    ],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_purged", delete_count: 1 }], stderr: "" },
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000002",
          status: "complete",
          owner_ids: ["aaaaaaaa-0000-4000-8000-000000000001"]
        }
      ],
      saved_data: [
        {
          user_id: "aaaaaaaa-0000-4000-8000-000000000001",
          ars_pkey: "00000000-0000-4000-8000-000000000002",
          is_deleted: false
        }
      ],
      query_views: [
        {
          user_id: "aaaaaaaa-0000-4000-8000-000000000001",
          pk: "00000000-0000-4000-8000-000000000002",
          is_deleted: false
        }
      ],
      working_views: [
        {
          user_id: "aaaaaaaa-0000-4000-8000-000000000001",
          pk: "00000000-0000-4000-8000-000000000002"
        }
      ]
    }
  }
];

console.log("# purge-unowned-queries");
let database = null;
try {
  database = await start_scratch_database();
  for (const { name, queries, saved_data, query_views, working_views, expected } of cases) {
    console.log(`\n${name}`);
    await empty_tables(database.pool);
    await database.pool.query(`
      INSERT INTO users (id, name, email)
      VALUES
        ('aaaaaaaa-0000-4000-8000-000000000001', 'user one', 'one@local.invalid'),
        ('aaaaaaaa-0000-4000-8000-000000000002', 'user two', 'two@local.invalid');`);
    for (const query of queries) {
      await database.pool.query(`
        INSERT INTO queries (pk, status, time_created, time_updated)
        VALUES ($1, $2, NOW() - make_interval(days => $3), NOW() - make_interval(days => $4));`,
        [query.pk, query.status, query.days_since_creation, query.days_since_update]);
      for (const owner_id of query.owner_ids) {
        await database.pool.query(`
          INSERT INTO query_to_user (qid, uid)
          SELECT id, $2 FROM queries WHERE pk = $1;`, [query.pk, owner_id]);
      }
    }
    for (const save of saved_data) {
      await database.pool.query(`
        INSERT INTO user_saved_data (user_id, save_type, ars_pkey, deleted)
        VALUES ($1, 'query', $2, $3);`, [save.user_id, save.ars_pkey, save.is_deleted]);
    }
    for (const view of query_views) {
      const filter_state = await database.pool.query(`
        INSERT INTO user_filter_state (user_id, label, version, state)
        VALUES ($1, 'preset', 1, $2)
        RETURNING id;`, [view.user_id, { pk: view.pk }]);
      await database.pool.query(`
        INSERT INTO query_view (uid, qid, filter_state_id, time_deleted)
        SELECT $1, id, $2, CASE WHEN $3 THEN NOW() END FROM queries WHERE pk = $4;`,
        [view.user_id, filter_state.rows[0].id, view.is_deleted, view.pk]);
    }
    for (const working_view of working_views) {
      await database.pool.query(`
        INSERT INTO query_working_view (uid, qid, version, state)
        SELECT $1, id, 1, '{}' FROM queries WHERE pk = $2;`, [working_view.user_id, working_view.pk]);
    }

    const run = await run_cron_script("purge-unowned-queries", database.port, "127.0.0.1:1", []);
    const stored_queries = await database.pool.query(`
      SELECT
        q.pk,
        q.status,
        COALESCE(array_agg(qtu.uid::text ORDER BY qtu.uid) FILTER (WHERE qtu.uid IS NOT NULL), '{}') AS owner_ids
      FROM queries AS q
      LEFT JOIN query_to_user AS qtu ON qtu.qid = q.id
      GROUP BY q.pk, q.status
      ORDER BY q.pk;`);
    const stored_saved_data = await database.pool.query(`
      SELECT user_id, ars_pkey, deleted AS is_deleted
      FROM user_saved_data
      ORDER BY id;`);
    const stored_query_views = await database.pool.query(`
      SELECT qv.uid AS user_id, q.pk, qv.time_deleted IS NOT NULL AS is_deleted
      FROM query_view AS qv
      LEFT JOIN queries AS q ON q.id = qv.qid
      ORDER BY qv.id;`);
    const stored_working_views = await database.pool.query(`
      SELECT qwv.uid AS user_id, q.pk
      FROM query_working_view AS qwv
      LEFT JOIN queries AS q ON q.id = qwv.qid
      ORDER BY qwv.qid, qwv.uid;`);
    check({ exit_code: run.exit_code, log_lines: read_log_lines(run.stdout), stderr: run.stderr }, expected.run,
      "exit code and output");
    check(stored_queries.rows, expected.queries, "stored queries and their owners");
    check(stored_saved_data.rows, expected.saved_data, "stored saved data");
    check(stored_query_views.rows, expected.query_views, "stored query views");
    check(stored_working_views.rows, expected.working_views, "stored working views");
  }

  console.log("\nan unreachable database fails the run");
  const unreachable_run = await run_cron_script("purge-unowned-queries", "1", "127.0.0.1:1", []);
  check(
    {
      exit_code: unreachable_run.exit_code,
      failure_lines: read_log_lines(unreachable_run.stdout).filter((line) => line.msg === "query_purge_failed"),
      stderr: unreachable_run.stderr
    },
    {
      exit_code: 1,
      failure_lines: [
        {
          level: 50,
          msg: "query_purge_failed",
          err: { type: "Error", message: "connect ECONNREFUSED 127.0.0.1:1" }
        }
      ],
      stderr: ""
    },
    "exit code and failure output");

  console.log("\nmore config arguments than the script accepts fail the run and delete no query");
  await empty_tables(database.pool);
  await database.pool.query(`
    INSERT INTO queries (pk, time_created)
    VALUES ('00000000-0000-4000-8000-000000000001', NOW() - INTERVAL '31 days');`);
  const unconfigured_run = await run_cron_script("purge-unowned-queries", database.port, "127.0.0.1:1",
    ["unexpected-argument"]);
  const kept_queries = await database.pool.query("SELECT pk FROM queries;");
  check(
    {
      exit_code: unconfigured_run.exit_code,
      log_lines: read_log_lines(unconfigured_run.stdout),
      stderr: unconfigured_run.stderr
    },
    {
      exit_code: 1,
      log_lines: [
        {
          level: 50,
          msg: "query_purge_failed",
          err: { type: "Error", message: "Unsupported number of config file args (3) at startup. Exiting." }
        }
      ],
      stderr: ""
    },
    "exit code and output");
  check(kept_queries.rows, [{ pk: "00000000-0000-4000-8000-000000000001" }], "stored queries");

  console.log("\na config that sets the log level to error leaves a successful run without output");
  await empty_tables(database.pool);
  const quiet_run = await run_cron_script("purge-unowned-queries", database.port, "127.0.0.1:1", [],
    { log_level: "error" });
  check({ exit_code: quiet_run.exit_code, log_lines: read_log_lines(quiet_run.stdout), stderr: quiet_run.stderr },
    { exit_code: 0, log_lines: [], stderr: "" },
    "exit code and output");
} catch (err) {
  fail(`unexpected error: ${err.stack}`);
} finally {
  if (database !== null) await database.stop();
}

finish();
