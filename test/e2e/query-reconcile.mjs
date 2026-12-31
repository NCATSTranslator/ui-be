import { createHarness } from "#test/lib/api-harness.mjs";
import {
  read_log_lines, read_queries, run_cron_script, start_fake_ars, start_scratch_database, store_queries
} from "#test/lib/e2e-harness.mjs";

const { check, fail, finish } = createHarness();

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
      run: {
        exit_code: 0,
        log_lines: [{ level: 30, msg: "queries_reconciled", update_count: 1, timeout_count: 0 }],
        stderr: ""
      },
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
      run: { exit_code: 0, log_lines: [], stderr: "" },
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
      run: {
        exit_code: 0,
        log_lines: [{ level: 30, msg: "queries_reconciled", update_count: 1, timeout_count: 0 }],
        stderr: ""
      },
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
      run: { exit_code: 0, log_lines: [], stderr: "" },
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
      run: {
        exit_code: 0,
        log_lines: [{ level: 30, msg: "queries_reconciled", update_count: 1, timeout_count: 0 }],
        stderr: ""
      },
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
      run: { exit_code: 0, log_lines: [], stderr: "" },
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
      run: { exit_code: 0, log_lines: [], stderr: "" },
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
      run: { exit_code: 0, log_lines: [], stderr: "" },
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
      run: { exit_code: 0, log_lines: [], stderr: "" },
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
      run: { exit_code: 0, log_lines: [], stderr: "" },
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
      run: { exit_code: 0, log_lines: [], stderr: "" },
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
  },
  {
    name: "a running query not updated for 6 minutes that the ARS still reports as running is timed out",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 6,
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
      run: {
        exit_code: 0,
        log_lines: [{ level: 30, msg: "queries_reconciled", update_count: 0, timeout_count: 1 }],
        stderr: ""
      },
      ars_requests: [
        { method: "POST", path: "/ars/api/get_status", pks: ["00000000-0000-4000-8000-000000000001"] }
      ],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "error",
          metadata: { aras: ["ara-a"], error_details: { reason: "timeout" } },
          was_updated: true
        }
      ]
    }
  },
  {
    name: "a running query not updated for 6 minutes that the ARS reports as done is completed, not timed out",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 6,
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
      run: {
        exit_code: 0,
        log_lines: [{ level: 30, msg: "queries_reconciled", update_count: 1, timeout_count: 0 }],
        stderr: ""
      },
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
    name: "a running query not updated for 6 minutes that the ARS returns no record for is timed out",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 6,
        metadata: { aras: ["ara-a"] }
      }
    ],
    ars_records: [],
    expected: {
      run: {
        exit_code: 0,
        log_lines: [{ level: 30, msg: "queries_reconciled", update_count: 0, timeout_count: 1 }],
        stderr: ""
      },
      ars_requests: [
        { method: "POST", path: "/ars/api/get_status", pks: ["00000000-0000-4000-8000-000000000001"] }
      ],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "error",
          metadata: { aras: ["ara-a"], error_details: { reason: "timeout" } },
          was_updated: true
        }
      ]
    }
  },
  {
    name: "a running query not updated for 6 minutes that the ARS reports a null status for is timed out",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 6,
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
      run: {
        exit_code: 0,
        log_lines: [{ level: 30, msg: "queries_reconciled", update_count: 0, timeout_count: 1 }],
        stderr: ""
      },
      ars_requests: [
        { method: "POST", path: "/ars/api/get_status", pks: ["00000000-0000-4000-8000-000000000001"] }
      ],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "error",
          metadata: { aras: ["ara-a"], error_details: { reason: "timeout" } },
          was_updated: true
        }
      ]
    }
  },
  {
    name: "a running query not updated for 6 minutes that the ARS reports more ARAs for is updated, not timed out",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 6,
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
      run: {
        exit_code: 0,
        log_lines: [{ level: 30, msg: "queries_reconciled", update_count: 1, timeout_count: 0 }],
        stderr: ""
      },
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
  }
];

const ars_failure_cases = [
  {
    name: "an ARS that answers with a server error fails the run and changes no query",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 6,
        metadata: { aras: ["ara-a"] }
      }
    ],
    ars_answer: { status: 500, body: "{\"detail\": \"Internal Server Error\"}" },
    expected: {
      run: {
        exit_code: 1,
        log_lines: [
          {
            level: 50,
            msg: "query_reconcile_failed",
            err: {
              type: "QueryClientError",
              message: "Error getting notification statuses",
              upstreamError: { type: "HTTPError" }
            }
          }
        ],
        stderr: ""
      },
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
    name: "an ARS that answers with a body that is not JSON fails the run and changes no query",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 6,
        metadata: { aras: ["ara-a"] }
      }
    ],
    ars_answer: { status: 200, body: "<html>Bad Gateway</html>" },
    expected: {
      run: {
        exit_code: 1,
        log_lines: [
          {
            level: 50,
            msg: "query_reconcile_failed",
            err: {
              type: "QueryClientError",
              message: "Error getting notification statuses",
              upstreamError: { type: "Error" }
            }
          }
        ],
        stderr: ""
      },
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
  }
];

console.log("# reconcile-query-state");
let database = null;
try {
  database = await start_scratch_database();
  for (const { name, queries, ars_records, expected } of cases) {
    console.log(`\n${name}`);
    await store_queries(database.pool, queries);
    const ars = await start_fake_ars(async () => ({ status: 200, body: JSON.stringify(ars_records) }));
    try {
      const run = await run_cron_script("reconcile-query-state", database.port, ars.host, []);
      check({ exit_code: run.exit_code, log_lines: read_log_lines(run.stdout), stderr: run.stderr }, expected.run,
        "exit code and output");
      check(ars.requests, expected.ars_requests, "requests the ARS received");
      check(await read_queries(database.pool), expected.queries, "stored queries");
    } finally {
      await ars.stop();
    }
  }

  console.log("\nmore than 200 stale queries are asked about in batches of 200");
  const batch_queries = [];
  const batch_records = [];
  for (let i = 1; i <= 201; i++) {
    const pk = `00000000-0000-4000-8000-${String(i).padStart(12, "0")}`;
    batch_queries.push({ pk: pk, status: "running", minutes_since_update: 3, metadata: { aras: [] } });
    batch_records.push({ pk: pk, status: "Done", merged_list: [["mv-1", "ara-a"]], stats: null });
  }
  await store_queries(database.pool, batch_queries);
  const batch_ars = await start_fake_ars(async () => ({ status: 200, body: JSON.stringify(batch_records) }));
  try {
    const run = await run_cron_script("reconcile-query-state", database.port, batch_ars.host, []);
    const stored = await database.pool.query(`
      SELECT status, metadata, COUNT(*)::int AS count
      FROM queries
      GROUP BY status, metadata;`);
    check({ exit_code: run.exit_code, log_lines: read_log_lines(run.stdout), stderr: run.stderr },
      {
        exit_code: 0,
        log_lines: [{ level: 30, msg: "queries_reconciled", update_count: 201, timeout_count: 0 }],
        stderr: ""
      },
      "exit code and output");
    check(batch_ars.requests.map((request) => request.pks.length), [200, 1],
      "sizes of the requests the ARS received");
    check(new Set(batch_ars.requests.flatMap((request) => request.pks)).size, 201,
      "distinct queries the ARS was asked about");
    check(stored.rows, [{ status: "complete", metadata: { aras: ["ara-a"] }, count: 201 }], "stored queries");
  } finally {
    await batch_ars.stop();
  }

  for (const { name, queries, ars_answer, expected } of ars_failure_cases) {
    console.log(`\n${name}`);
    await store_queries(database.pool, queries);
    const ars = await start_fake_ars(async () => ars_answer);
    try {
      const run = await run_cron_script("reconcile-query-state", database.port, ars.host, []);
      check(
        {
          exit_code: run.exit_code,
          log_lines: read_log_lines(run.stdout),
          stderr: run.stderr
        },
        expected.run,
        "exit code and output");
      check(ars.requests, expected.ars_requests, "requests the ARS received");
      check(await read_queries(database.pool), expected.queries, "stored queries");
    } finally {
      await ars.stop();
    }
  }

  console.log("\nan error page sent by the ARS is left out of the log");
  await store_queries(database.pool, [
    {
      pk: "00000000-0000-4000-8000-000000000001",
      status: "running",
      minutes_since_update: 6,
      metadata: { aras: ["ara-a"] }
    }
  ]);
  const error_page_ars = await start_fake_ars(async () => ({
    status: 502,
    body: "<html><body>ARS error page</body></html>"
  }));
  try {
    const run = await run_cron_script("reconcile-query-state", database.port, error_page_ars.host, []);
    check({ exit_code: run.exit_code, log_lines: read_log_lines(run.stdout), stderr: run.stderr },
      {
        exit_code: 1,
        log_lines: [
          {
            level: 50,
            msg: "query_reconcile_failed",
            err: {
              type: "QueryClientError",
              message: "Error getting notification statuses",
              upstreamError: { type: "HTTPError" }
            }
          }
        ],
        stderr: ""
      },
      "exit code and output");
    check(run.stdout.includes("ARS error page"), false, "the error page is absent from the output");
  } finally {
    await error_page_ars.stop();
  }

  console.log("\nan ARS that refuses the connection fails the run and changes no query");
  await store_queries(database.pool, [
    {
      pk: "00000000-0000-4000-8000-000000000001",
      status: "running",
      minutes_since_update: 6,
      metadata: { aras: ["ara-a"] }
    }
  ]);
  const stopped_ars = await start_fake_ars(async () => ({ status: 200, body: "[]" }));
  await stopped_ars.stop();
  const refused_run = await run_cron_script("reconcile-query-state", database.port, stopped_ars.host, []);
  check(
    {
      exit_code: refused_run.exit_code,
      log_lines: read_log_lines(refused_run.stdout),
      stderr: refused_run.stderr
    },
    {
      exit_code: 1,
      log_lines: [
        {
          level: 50,
          msg: "query_reconcile_failed",
          err: {
            type: "QueryClientError",
            message: "Error getting notification statuses",
            upstreamError: { type: "TypeError" }
          }
        }
      ],
      stderr: ""
    },
    "exit code and output");
  check(refused_run.stdout.includes("ECONNREFUSED"), true, "the connection was refused");
  check(await read_queries(database.pool),
    [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        metadata: { aras: ["ara-a"] },
        was_updated: false
      }
    ],
    "stored queries");

  console.log("\na query completed by a callback while the ARS is answering is not overwritten");
  await store_queries(database.pool, [
    {
      pk: "00000000-0000-4000-8000-000000000001",
      status: "running",
      minutes_since_update: 3,
      metadata: { aras: ["ara-a"] }
    }
  ]);
  const racing_ars = await start_fake_ars(async () => {
    await database.pool.query(`
      UPDATE queries
      SET status = 'complete', time_updated = NOW(), metadata = '{"aras": ["ara-c"]}'
      WHERE pk = '00000000-0000-4000-8000-000000000001';`);
    return {
      status: 200,
      body: JSON.stringify([
        { pk: "00000000-0000-4000-8000-000000000001", status: "Error", merged_list: null, stats: null }
      ])
    };
  });
  try {
    const run = await run_cron_script("reconcile-query-state", database.port, racing_ars.host, []);
    check({ exit_code: run.exit_code, log_lines: read_log_lines(run.stdout), stderr: run.stderr },
      { exit_code: 0, log_lines: [], stderr: "" },
      "exit code and output");
    check(racing_ars.requests,
      [{ method: "POST", path: "/ars/api/get_status", pks: ["00000000-0000-4000-8000-000000000001"] }],
      "requests the ARS received");
    check(await read_queries(database.pool),
      [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "complete",
          metadata: { aras: ["ara-c"] },
          was_updated: true
        }
      ],
      "stored queries");
  } finally {
    await racing_ars.stop();
  }

  console.log("\nan unreachable database fails the run before the ARS is asked");
  const unasked_ars = await start_fake_ars(async () => ({ status: 200, body: "[]" }));
  try {
    const run = await run_cron_script("reconcile-query-state", "1", unasked_ars.host, []);
    check(
      {
        exit_code: run.exit_code,
        failure_lines: read_log_lines(run.stdout).filter((line) => line.msg === "query_reconcile_failed"),
        stderr: run.stderr
      },
      {
        exit_code: 1,
        failure_lines: [
          {
            level: 50,
            msg: "query_reconcile_failed",
            err: { type: "Error", message: "connect ECONNREFUSED 127.0.0.1:1" }
          }
        ],
        stderr: ""
      },
      "exit code and failure output");
    check(unasked_ars.requests, [], "requests the ARS received");
  } finally {
    await unasked_ars.stop();
  }

  console.log("\nmore config arguments than the script accepts fail the run before the ARS is asked");
  await store_queries(database.pool, [
    {
      pk: "00000000-0000-4000-8000-000000000001",
      status: "running",
      minutes_since_update: 6,
      metadata: { aras: ["ara-a"] }
    }
  ]);
  const unconfigured_ars = await start_fake_ars(async () => ({
    status: 200,
    body: JSON.stringify([
      { pk: "00000000-0000-4000-8000-000000000001", status: "Done", merged_list: [["mv-1", "ara-a"]], stats: null }
    ])
  }));
  try {
    const run = await run_cron_script("reconcile-query-state", database.port, unconfigured_ars.host,
      ["unexpected-argument"]);
    check({ exit_code: run.exit_code, log_lines: read_log_lines(run.stdout), stderr: run.stderr },
      {
        exit_code: 1,
        log_lines: [
          {
            level: 50,
            msg: "query_reconcile_failed",
            err: { type: "Error", message: "Unsupported number of config file args (3) at startup. Exiting." }
          }
        ],
        stderr: ""
      },
      "exit code and output");
    check(unconfigured_ars.requests, [], "requests the ARS received");
    check(await read_queries(database.pool),
      [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "running",
          metadata: { aras: ["ara-a"] },
          was_updated: false
        }
      ],
      "stored queries");
  } finally {
    await unconfigured_ars.stop();
  }

  console.log("\na config that sets the log level to error leaves a run that updates a query without output");
  await store_queries(database.pool, [
    {
      pk: "00000000-0000-4000-8000-000000000001",
      status: "running",
      minutes_since_update: 3,
      metadata: { aras: ["ara-a"] }
    }
  ]);
  const quiet_ars = await start_fake_ars(async () => ({
    status: 200,
    body: JSON.stringify([
      { pk: "00000000-0000-4000-8000-000000000001", status: "Done", merged_list: [["mv-1", "ara-a"]], stats: null }
    ])
  }));
  try {
    const run = await run_cron_script("reconcile-query-state", database.port, quiet_ars.host, [],
      { log_level: "error" });
    check({ exit_code: run.exit_code, log_lines: read_log_lines(run.stdout), stderr: run.stderr },
      { exit_code: 0, log_lines: [], stderr: "" },
      "exit code and output");
    check(await read_queries(database.pool),
      [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "complete",
          metadata: { aras: ["ara-a"] },
          was_updated: true
        }
      ],
      "stored queries");
  } finally {
    await quiet_ars.stop();
  }
} catch (err) {
  fail(`unexpected error: ${err.stack}`);
} finally {
  if (database !== null) await database.stop();
}

finish();
