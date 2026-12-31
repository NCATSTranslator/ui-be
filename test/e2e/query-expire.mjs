import { createHarness } from "#test/lib/api-harness.mjs";
import {
  read_queries, run_cron_script, start_fake_ars, start_scratch_database, store_queries
} from "#test/lib/e2e-harness.mjs";

const { check, fail, finish } = createHarness();

const cases = [
  {
    name: "a complete query the ARS reports a null status for is expired and keeps its metadata",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "complete",
        minutes_since_update: 60,
        metadata: { aras: ["ara-a"] }
      }
    ],
    ars_records: [
      { pk: "00000000-0000-4000-8000-000000000001", status: null, merged_list: null, stats: null }
    ],
    expected: {
      run: { exit_code: 0, stdout: "Expired 1 queries\n", stderr: "" },
      ars_requests: [
        { method: "POST", path: "/ars/api/get_status", pks: ["00000000-0000-4000-8000-000000000001"] }
      ],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "expired",
          metadata: { aras: ["ara-a"] },
          was_updated: true
        }
      ]
    }
  },
  {
    name: "complete queries the ARS reports any status for are kept",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "complete",
        minutes_since_update: 60,
        metadata: { aras: ["ara-a"] }
      },
      {
        pk: "00000000-0000-4000-8000-000000000002",
        status: "complete",
        minutes_since_update: 60,
        metadata: { aras: ["ara-a"] }
      },
      {
        pk: "00000000-0000-4000-8000-000000000003",
        status: "complete",
        minutes_since_update: 60,
        metadata: { aras: ["ara-a"] }
      },
      {
        pk: "00000000-0000-4000-8000-000000000004",
        status: "complete",
        minutes_since_update: 60,
        metadata: { aras: ["ara-a"] }
      }
    ],
    ars_records: [
      { pk: "00000000-0000-4000-8000-000000000001", status: "Done", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000002", status: "Running", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000003", status: "Error", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000004", status: "Paused", merged_list: null, stats: null }
    ],
    expected: {
      run: { exit_code: 0, stdout: "Expired 0 queries\n", stderr: "" },
      ars_requests: [
        {
          method: "POST",
          path: "/ars/api/get_status",
          pks: [
            "00000000-0000-4000-8000-000000000001",
            "00000000-0000-4000-8000-000000000002",
            "00000000-0000-4000-8000-000000000003",
            "00000000-0000-4000-8000-000000000004"
          ]
        }
      ],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "complete",
          metadata: { aras: ["ara-a"] },
          was_updated: false
        },
        {
          pk: "00000000-0000-4000-8000-000000000002",
          status: "complete",
          metadata: { aras: ["ara-a"] },
          was_updated: false
        },
        {
          pk: "00000000-0000-4000-8000-000000000003",
          status: "complete",
          metadata: { aras: ["ara-a"] },
          was_updated: false
        },
        {
          pk: "00000000-0000-4000-8000-000000000004",
          status: "complete",
          metadata: { aras: ["ara-a"] },
          was_updated: false
        }
      ]
    }
  },
  {
    name: "a complete query the ARS returns no record for is kept",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "complete",
        minutes_since_update: 60,
        metadata: { aras: ["ara-a"] }
      }
    ],
    ars_records: [],
    expected: {
      run: { exit_code: 0, stdout: "Expired 0 queries\n", stderr: "" },
      ars_requests: [
        { method: "POST", path: "/ars/api/get_status", pks: ["00000000-0000-4000-8000-000000000001"] }
      ],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "complete",
          metadata: { aras: ["ara-a"] },
          was_updated: false
        }
      ]
    }
  },
  {
    name: "running, errored and expired queries are not complete, so the ARS is not asked",
    queries: [
      {
        pk: "00000000-0000-4000-8000-000000000001",
        status: "running",
        minutes_since_update: 60,
        metadata: { aras: ["ara-a"] }
      },
      {
        pk: "00000000-0000-4000-8000-000000000002",
        status: "error",
        minutes_since_update: 60,
        metadata: { aras: ["ara-a"] }
      },
      {
        pk: "00000000-0000-4000-8000-000000000003",
        status: "expired",
        minutes_since_update: 60,
        metadata: { aras: ["ara-a"] }
      }
    ],
    ars_records: [
      { pk: "00000000-0000-4000-8000-000000000001", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000002", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000003", status: null, merged_list: null, stats: null }
    ],
    expected: {
      run: { exit_code: 0, stdout: "Expired 0 queries\n", stderr: "" },
      ars_requests: [],
      queries: [
        {
          pk: "00000000-0000-4000-8000-000000000001",
          status: "running",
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
    name: "a run with no queries does not ask the ARS and reports that nothing was expired",
    queries: [],
    ars_records: [],
    expected: {
      run: { exit_code: 0, stdout: "Expired 0 queries\n", stderr: "" },
      ars_requests: [],
      queries: []
    }
  }
];

console.log("# expire-queries");
let database = null;
try {
  database = await start_scratch_database();
  for (const { name, queries, ars_records, expected } of cases) {
    console.log(`\n${name}`);
    await store_queries(database.pool, queries);
    const ars = await start_fake_ars(async () => ({ status: 200, body: JSON.stringify(ars_records) }));
    try {
      const run = await run_cron_script("expire-queries", database.port, ars.host, []);
      check(run, expected.run, "exit code and output");
      check(ars.requests, expected.ars_requests, "requests the ARS received");
      check(await read_queries(database.pool), expected.queries, "stored queries");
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
