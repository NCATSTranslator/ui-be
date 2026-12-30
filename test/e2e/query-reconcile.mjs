import { isDeepStrictEqual } from "node:util";
import { createHarness } from "#test/lib/api-harness.mjs";
import { run_cron_script, start_fake_ars, start_scratch_database } from "#test/lib/e2e-harness.mjs";

const { ok, fail, finish } = createHarness();

const cases = [
  {
    name: "a stale running query the ARS reports as done is completed with its ARAs and counts",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 3,
        metadata: { aras: ["ara-a"] }
      }
    ],
    ars_records: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "Done",
        merged_list: [["mv-2", "ara-b"], ["mv-1", "ara-a"]],
        stats: { results: 7, auxiliary_graphs: 3 }
      }
    ],
    expected: {
      run: { exit_code: 0, stdout: "Updated 1 rows\n", stderr: "" },
      ars_requests: [
        { method: "POST", path: "/ars/api/get_status", pks: ["00000000-0000-4000-8000-000000000001"] }
      ],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "complete",
          metadata: { aras: ["ara-a", "ara-b"], stats: { result_count: 7, aux_graph_count: 3 } },
          was_updated: true
        }
      ]
    }
  },
  {
    name: "a stale running query the ARS still reports as running with the same ARAs is left alone",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 3,
        metadata: { aras: ["ara-a"] }
      }
    ],
    ars_records: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "Running",
        merged_list: [["mv-1", "ara-a"]],
        stats: null
      }
    ],
    expected: {
      run: { exit_code: 0, stdout: "", stderr: "" },
      ars_requests: [
        { method: "POST", path: "/ars/api/get_status", pks: ["00000000-0000-4000-8000-000000000001"] }
      ],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "running",
          metadata: { aras: ["ara-a"] },
          was_updated: false
        }
      ]
    }
  },
  {
    name: "a stale running query the ARS reports more ARAs for stays running and gains the ARAs",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 3,
        metadata: { aras: ["ara-a"] }
      }
    ],
    ars_records: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "Running",
        merged_list: [["mv-2", "ara-b"], ["mv-1", "ara-a"]],
        stats: null
      }
    ],
    expected: {
      run: { exit_code: 0, stdout: "Updated 1 rows\n", stderr: "" },
      ars_requests: [
        { method: "POST", path: "/ars/api/get_status", pks: ["00000000-0000-4000-8000-000000000001"] }
      ],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "running",
          metadata: { aras: ["ara-a", "ara-b"] },
          was_updated: true
        }
      ]
    }
  },
  {
    name: "a stale running query the ARS reports fewer ARAs for is left alone",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 3,
        metadata: { aras: ["ara-a", "ara-b"] }
      }
    ],
    ars_records: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "Running",
        merged_list: [["mv-1", "ara-a"]],
        stats: null
      }
    ],
    expected: {
      run: { exit_code: 0, stdout: "", stderr: "" },
      ars_requests: [
        { method: "POST", path: "/ars/api/get_status", pks: ["00000000-0000-4000-8000-000000000001"] }
      ],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "running",
          metadata: { aras: ["ara-a", "ara-b"] },
          was_updated: false
        }
      ]
    }
  },
  {
    name: "a stale running query the ARS reports as errored without a merged list is errored and keeps its ARAs",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 3,
        metadata: { aras: ["ara-a"] }
      }
    ],
    ars_records: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "Error",
        merged_list: null,
        stats: null
      }
    ],
    expected: {
      run: { exit_code: 0, stdout: "Updated 1 rows\n", stderr: "" },
      ars_requests: [
        { method: "POST", path: "/ars/api/get_status", pks: ["00000000-0000-4000-8000-000000000001"] }
      ],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "error",
          metadata: { aras: ["ara-a"] },
          was_updated: true
        }
      ]
    }
  },
  {
    name: "a stale running query the ARS reports a null status for is left alone",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 3,
        metadata: { aras: ["ara-a"] }
      }
    ],
    ars_records: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: null,
        merged_list: null,
        stats: null
      }
    ],
    expected: {
      run: { exit_code: 0, stdout: "", stderr: "" },
      ars_requests: [
        { method: "POST", path: "/ars/api/get_status", pks: ["00000000-0000-4000-8000-000000000001"] }
      ],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "running",
          metadata: { aras: ["ara-a"] },
          was_updated: false
        }
      ]
    }
  },
  {
    name: "a stale running query the ARS reports an unrecognised status for is left alone",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 3,
        metadata: { aras: ["ara-a"] }
      }
    ],
    ars_records: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "Paused",
        merged_list: [["mv-2", "ara-b"], ["mv-1", "ara-a"]],
        stats: { results: 7, auxiliary_graphs: 3 }
      }
    ],
    expected: {
      run: { exit_code: 0, stdout: "", stderr: "" },
      ars_requests: [
        { method: "POST", path: "/ars/api/get_status", pks: ["00000000-0000-4000-8000-000000000001"] }
      ],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "running",
          metadata: { aras: ["ara-a"] },
          was_updated: false
        }
      ]
    }
  },
  {
    name: "a stale running query the ARS returns no record for is left alone",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 3,
        metadata: { aras: ["ara-a"] }
      }
    ],
    ars_records: [],
    expected: {
      run: { exit_code: 0, stdout: "", stderr: "" },
      ars_requests: [
        { method: "POST", path: "/ars/api/get_status", pks: ["00000000-0000-4000-8000-000000000001"] }
      ],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "running",
          metadata: { aras: ["ara-a"] },
          was_updated: false
        }
      ]
    }
  },
  {
    name: "a running query updated a minute ago is not stale, so the ARS is not asked",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 1,
        metadata: { aras: ["ara-a"] }
      }
    ],
    ars_records: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "Done",
        merged_list: [["mv-2", "ara-b"], ["mv-1", "ara-a"]],
        stats: { results: 7, auxiliary_graphs: 3 }
      }
    ],
    expected: {
      run: { exit_code: 0, stdout: "", stderr: "" },
      ars_requests: [],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "running",
          metadata: { aras: ["ara-a"] },
          was_updated: false
        }
      ]
    }
  },
  {
    name: "complete, errored and expired queries are never stale, so the ARS is not asked",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "complete",
        minutes_since_update: 9,
        metadata: { aras: ["ara-a"] }
      },
      {
        pk: "00000000-0000-4000-8000-000000000002",
        status: "error",
        minutes_since_update: 9,
        metadata: { aras: ["ara-a"] }
      },
      {
        pk: "00000000-0000-4000-8000-000000000003",
        status: "expired",
        minutes_since_update: 9,
        metadata: { aras: ["ara-a"] }
      }
    ],
    ars_records: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "Running",
        merged_list: [["mv-2", "ara-b"], ["mv-1", "ara-a"]],
        stats: null
      },
      {
        pk: "00000000-0000-4000-8000-000000000002",
        status: "Done",
        merged_list: [["mv-2", "ara-b"], ["mv-1", "ara-a"]],
        stats: { results: 7, auxiliary_graphs: 3 }
      },
      {
        pk: "00000000-0000-4000-8000-000000000003",
        status: "Done",
        merged_list: [["mv-2", "ara-b"], ["mv-1", "ara-a"]],
        stats: { results: 7, auxiliary_graphs: 3 }
      }
    ],
    expected: {
      run: { exit_code: 0, stdout: "", stderr: "" },
      ars_requests: [],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "complete",
          metadata: { aras: ["ara-a"] },
          was_updated: false
        },
        {
          pk: "00000000-0000-4000-8000-000000000002",
          status: "error",
          metadata: { aras: ["ara-a"] },
          was_updated: false
        },
        {
          pk: "00000000-0000-4000-8000-000000000003",
          status: "expired",
          metadata: { aras: ["ara-a"] },
          was_updated: false
        }
      ]
    }
  },
  {
    name: "an ARS record for a query that was not asked about is ignored",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 3,
        metadata: { aras: ["ara-a"] }
      },
      {
        pk: "00000000-0000-4000-8000-000000000002",
        status: "running",
        minutes_since_update: 1,
        metadata: { aras: ["ara-a"] }
      }
    ],
    ars_records: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "Running",
        merged_list: [["mv-1", "ara-a"]],
        stats: null
      },
      {
        pk: "00000000-0000-4000-8000-000000000002",
        status: "Done",
        merged_list: [["mv-2", "ara-b"], ["mv-1", "ara-a"]],
        stats: { results: 7, auxiliary_graphs: 3 }
      }
    ],
    expected: {
      run: { exit_code: 0, stdout: "", stderr: "" },
      ars_requests: [
        { method: "POST", path: "/ars/api/get_status", pks: ["00000000-0000-4000-8000-000000000001"] }
      ],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "running",
          metadata: { aras: ["ara-a"] },
          was_updated: false
        },
        {
          pk: "00000000-0000-4000-8000-000000000002",
          status: "running",
          metadata: { aras: ["ara-a"] },
          was_updated: false
        }
      ]
    }
  }
];

function check(actual, expected, message) {
  const is_same = isDeepStrictEqual(actual, expected);
  ok(is_same, message);
  if (!is_same) {
    console.error(`      actual:   ${JSON.stringify(actual)}`);
    console.error(`      expected: ${JSON.stringify(expected)}`);
  }
}

console.log("# reconcile-query-state");
let database = null;
try {
  database = await start_scratch_database();
  for (const { name, queries, ars_records, expected } of cases) {
    console.log(`\n${name}`);
    await database.pool.query("TRUNCATE queries, query_to_user RESTART IDENTITY;");
    for (const query of queries) {
      await database.pool.query(`
        INSERT INTO queries (pk, status, time_updated, metadata)
        VALUES ($1, $2, NOW() - make_interval(mins => $3), $4);`,
        [query.pk, query.status, query.minutes_since_update, query.metadata]);
    }
    const ars = await start_fake_ars(ars_records);
    try {
      const run = await run_cron_script("reconcile-query-state", database.port, ars.host);
      const stored = await database.pool.query(`
        SELECT pk, status, metadata, time_updated > NOW() - INTERVAL '1 minute' AS was_updated
        FROM queries
        ORDER BY pk;`);
      check(run, expected.run, "exit code and output");
      check(ars.requests, expected.ars_requests, "requests the ARS received");
      check(stored.rows, expected.queries, "stored queries");
    } finally {
      await ars.stop();
    }
  }
} catch (err) {
  fail(`unexpected error: ${err.stack}`);
} finally {
  if (database !== null) await database.stop();
}

finish();
