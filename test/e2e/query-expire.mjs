import { createHarness } from "#test/lib/api-harness.mjs";
import {
  read_log_lines, read_queries, run_cron_script, start_fake_ars, start_scratch_database, store_queries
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
    script_args: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_expired", expire_count: 1 }], stderr: "" },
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
    script_args: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_expired", expire_count: 0 }], stderr: "" },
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
    script_args: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_expired", expire_count: 0 }], stderr: "" },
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
    script_args: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_expired", expire_count: 0 }], stderr: "" },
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
    script_args: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_expired", expire_count: 0 }], stderr: "" },
      ars_requests: [],
      queries: []
    }
  },
  {
    name: "a run where the ARS has no record of 6 of 10 complete queries is refused at the default limit of 50%",
    queries: [
      { pk: "00000000-0000-4000-8000-000000000001", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000002", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000003", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000004", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000005", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000006", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000007", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000008", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000009", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000010", status: "complete", minutes_since_update: 60, metadata: {} }
    ],
    ars_records: [
      { pk: "00000000-0000-4000-8000-000000000001", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000002", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000003", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000004", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000005", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000006", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000007", status: "Done", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000008", status: "Done", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000009", status: "Done", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000010", status: "Done", merged_list: null, stats: null }
    ],
    script_args: [],
    expected: {
      run: {
        exit_code: 1,
        log_lines: [
          {
            level: 50,
            msg: "query_expire_failed",
            err: {
              type: "Error",
              message: "The ARS has no record of 6 of 10 complete queries, which is over the limit of 50%. "
                + "No query was expired."
            }
          }
        ],
        stderr: ""
      },
      ars_requests: [
        {
          method: "POST",
          path: "/ars/api/get_status",
          pks: [
            "00000000-0000-4000-8000-000000000001",
            "00000000-0000-4000-8000-000000000002",
            "00000000-0000-4000-8000-000000000003",
            "00000000-0000-4000-8000-000000000004",
            "00000000-0000-4000-8000-000000000005",
            "00000000-0000-4000-8000-000000000006",
            "00000000-0000-4000-8000-000000000007",
            "00000000-0000-4000-8000-000000000008",
            "00000000-0000-4000-8000-000000000009",
            "00000000-0000-4000-8000-000000000010"
          ]
        }
      ],
      queries: [
        { pk: "00000000-0000-4000-8000-000000000001", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000002", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000003", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000004", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000005", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000006", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000007", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000008", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000009", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000010", status: "complete", metadata: {}, was_updated: false }
      ]
    }
  },
  {
    name: "a run where the ARS has no record of 5 of 10 complete queries goes ahead at the default limit of 50%",
    queries: [
      { pk: "00000000-0000-4000-8000-000000000001", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000002", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000003", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000004", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000005", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000006", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000007", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000008", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000009", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000010", status: "complete", minutes_since_update: 60, metadata: {} }
    ],
    ars_records: [
      { pk: "00000000-0000-4000-8000-000000000001", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000002", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000003", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000004", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000005", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000006", status: "Done", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000007", status: "Done", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000008", status: "Done", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000009", status: "Done", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000010", status: "Done", merged_list: null, stats: null }
    ],
    script_args: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_expired", expire_count: 5 }], stderr: "" },
      ars_requests: [
        {
          method: "POST",
          path: "/ars/api/get_status",
          pks: [
            "00000000-0000-4000-8000-000000000001",
            "00000000-0000-4000-8000-000000000002",
            "00000000-0000-4000-8000-000000000003",
            "00000000-0000-4000-8000-000000000004",
            "00000000-0000-4000-8000-000000000005",
            "00000000-0000-4000-8000-000000000006",
            "00000000-0000-4000-8000-000000000007",
            "00000000-0000-4000-8000-000000000008",
            "00000000-0000-4000-8000-000000000009",
            "00000000-0000-4000-8000-000000000010"
          ]
        }
      ],
      queries: [
        { pk: "00000000-0000-4000-8000-000000000001", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000002", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000003", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000004", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000005", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000006", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000007", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000008", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000009", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000010", status: "complete", metadata: {}, was_updated: false }
      ]
    }
  },
  {
    name: "a run where the ARS has no record of 9 of 9 complete queries goes ahead, as the limit needs 10 answers",
    queries: [
      { pk: "00000000-0000-4000-8000-000000000001", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000002", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000003", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000004", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000005", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000006", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000007", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000008", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000009", status: "complete", minutes_since_update: 60, metadata: {} }
    ],
    ars_records: [
      { pk: "00000000-0000-4000-8000-000000000001", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000002", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000003", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000004", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000005", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000006", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000007", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000008", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000009", status: null, merged_list: null, stats: null }
    ],
    script_args: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_expired", expire_count: 9 }], stderr: "" },
      ars_requests: [
        {
          method: "POST",
          path: "/ars/api/get_status",
          pks: [
            "00000000-0000-4000-8000-000000000001",
            "00000000-0000-4000-8000-000000000002",
            "00000000-0000-4000-8000-000000000003",
            "00000000-0000-4000-8000-000000000004",
            "00000000-0000-4000-8000-000000000005",
            "00000000-0000-4000-8000-000000000006",
            "00000000-0000-4000-8000-000000000007",
            "00000000-0000-4000-8000-000000000008",
            "00000000-0000-4000-8000-000000000009"
          ]
        }
      ],
      queries: [
        { pk: "00000000-0000-4000-8000-000000000001", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000002", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000003", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000004", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000005", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000006", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000007", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000008", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000009", status: "expired", metadata: {}, was_updated: true }
      ]
    }
  },
  {
    name: "a complete query the ARS returns no record for does not count toward the 10 answers the limit needs",
    queries: [
      { pk: "00000000-0000-4000-8000-000000000001", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000002", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000003", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000004", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000005", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000006", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000007", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000008", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000009", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000010", status: "complete", minutes_since_update: 60, metadata: {} }
    ],
    ars_records: [
      { pk: "00000000-0000-4000-8000-000000000001", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000002", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000003", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000004", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000005", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000006", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000007", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000008", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000009", status: null, merged_list: null, stats: null }
    ],
    script_args: [],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_expired", expire_count: 9 }], stderr: "" },
      ars_requests: [
        {
          method: "POST",
          path: "/ars/api/get_status",
          pks: [
            "00000000-0000-4000-8000-000000000001",
            "00000000-0000-4000-8000-000000000002",
            "00000000-0000-4000-8000-000000000003",
            "00000000-0000-4000-8000-000000000004",
            "00000000-0000-4000-8000-000000000005",
            "00000000-0000-4000-8000-000000000006",
            "00000000-0000-4000-8000-000000000007",
            "00000000-0000-4000-8000-000000000008",
            "00000000-0000-4000-8000-000000000009",
            "00000000-0000-4000-8000-000000000010"
          ]
        }
      ],
      queries: [
        { pk: "00000000-0000-4000-8000-000000000001", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000002", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000003", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000004", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000005", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000006", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000007", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000008", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000009", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000010", status: "complete", metadata: {}, was_updated: false }
      ]
    }
  },
  {
    name: "a run where the ARS has no record of 10 of 10 complete queries goes ahead at a limit of 100%",
    queries: [
      { pk: "00000000-0000-4000-8000-000000000001", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000002", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000003", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000004", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000005", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000006", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000007", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000008", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000009", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000010", status: "complete", minutes_since_update: 60, metadata: {} }
    ],
    ars_records: [
      { pk: "00000000-0000-4000-8000-000000000001", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000002", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000003", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000004", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000005", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000006", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000007", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000008", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000009", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000010", status: null, merged_list: null, stats: null }
    ],
    script_args: ["--max-expired-percent", "100"],
    expected: {
      run: { exit_code: 0, log_lines: [{ level: 30, msg: "queries_expired", expire_count: 10 }], stderr: "" },
      ars_requests: [
        {
          method: "POST",
          path: "/ars/api/get_status",
          pks: [
            "00000000-0000-4000-8000-000000000001",
            "00000000-0000-4000-8000-000000000002",
            "00000000-0000-4000-8000-000000000003",
            "00000000-0000-4000-8000-000000000004",
            "00000000-0000-4000-8000-000000000005",
            "00000000-0000-4000-8000-000000000006",
            "00000000-0000-4000-8000-000000000007",
            "00000000-0000-4000-8000-000000000008",
            "00000000-0000-4000-8000-000000000009",
            "00000000-0000-4000-8000-000000000010"
          ]
        }
      ],
      queries: [
        { pk: "00000000-0000-4000-8000-000000000001", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000002", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000003", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000004", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000005", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000006", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000007", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000008", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000009", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000010", status: "expired", metadata: {}, was_updated: true }
      ]
    }
  },
  {
    name: "a run where the ARS has no record of 1 of 10 complete queries is refused at a limit of 0%",
    queries: [
      { pk: "00000000-0000-4000-8000-000000000001", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000002", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000003", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000004", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000005", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000006", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000007", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000008", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000009", status: "complete", minutes_since_update: 60, metadata: {} },
      { pk: "00000000-0000-4000-8000-000000000010", status: "complete", minutes_since_update: 60, metadata: {} }
    ],
    ars_records: [
      { pk: "00000000-0000-4000-8000-000000000001", status: null, merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000002", status: "Done", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000003", status: "Done", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000004", status: "Done", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000005", status: "Done", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000006", status: "Done", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000007", status: "Done", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000008", status: "Done", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000009", status: "Done", merged_list: null, stats: null },
      { pk: "00000000-0000-4000-8000-000000000010", status: "Done", merged_list: null, stats: null }
    ],
    script_args: ["--max-expired-percent", "0"],
    expected: {
      run: {
        exit_code: 1,
        log_lines: [
          {
            level: 50,
            msg: "query_expire_failed",
            err: {
              type: "Error",
              message: "The ARS has no record of 1 of 10 complete queries, which is over the limit of 0%. "
                + "No query was expired."
            }
          }
        ],
        stderr: ""
      },
      ars_requests: [
        {
          method: "POST",
          path: "/ars/api/get_status",
          pks: [
            "00000000-0000-4000-8000-000000000001",
            "00000000-0000-4000-8000-000000000002",
            "00000000-0000-4000-8000-000000000003",
            "00000000-0000-4000-8000-000000000004",
            "00000000-0000-4000-8000-000000000005",
            "00000000-0000-4000-8000-000000000006",
            "00000000-0000-4000-8000-000000000007",
            "00000000-0000-4000-8000-000000000008",
            "00000000-0000-4000-8000-000000000009",
            "00000000-0000-4000-8000-000000000010"
          ]
        }
      ],
      queries: [
        { pk: "00000000-0000-4000-8000-000000000001", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000002", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000003", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000004", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000005", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000006", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000007", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000008", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000009", status: "complete", metadata: {}, was_updated: false },
        { pk: "00000000-0000-4000-8000-000000000010", status: "complete", metadata: {}, was_updated: false }
      ]
    }
  }
];

const ars_failure_cases = [
  {
    name: "an ARS that answers with a server error fails the run and expires no query",
    queries: [
      { pk: "00000000-0000-4000-8000-000000000001", status: "complete", minutes_since_update: 60, metadata: {} }
    ],
    ars_answer: { status: 500, body: "{\"detail\": \"Internal Server Error\"}" },
    expected: {
      run: {
        exit_code: 1,
        log_lines: [
          {
            level: 50,
            msg: "query_expire_failed",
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
        { pk: "00000000-0000-4000-8000-000000000001", status: "complete", metadata: {}, was_updated: false }
      ]
    }
  },
  {
    name: "an ARS that answers with a body that is not JSON fails the run and expires no query",
    queries: [
      { pk: "00000000-0000-4000-8000-000000000001", status: "complete", minutes_since_update: 60, metadata: {} }
    ],
    ars_answer: { status: 200, body: "<html>Bad Gateway</html>" },
    expected: {
      run: {
        exit_code: 1,
        log_lines: [
          {
            level: 50,
            msg: "query_expire_failed",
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
        { pk: "00000000-0000-4000-8000-000000000001", status: "complete", metadata: {}, was_updated: false }
      ]
    }
  }
];

console.log("# expire-queries");
let database = null;
try {
  database = await start_scratch_database();
  for (const { name, queries, ars_records, script_args, expected } of cases) {
    console.log(`\n${name}`);
    await store_queries(database.pool, queries);
    const ars = await start_fake_ars(async () => ({ status: 200, body: JSON.stringify(ars_records) }));
    try {
      const run = await run_cron_script("expire-queries", database.port, ars.host, script_args);
      check({ exit_code: run.exit_code, log_lines: read_log_lines(run.stdout), stderr: run.stderr }, expected.run,
        "exit code and output");
      check(ars.requests, expected.ars_requests, "requests the ARS received");
      check(await read_queries(database.pool), expected.queries, "stored queries");
    } finally {
      await ars.stop();
    }
  }

  console.log("\na limit that is not a number fails the run before the ARS is asked");
  await store_queries(database.pool, [
    { pk: "00000000-0000-4000-8000-000000000001", status: "complete", minutes_since_update: 60, metadata: {} }
  ]);
  const unasked_ars = await start_fake_ars(async () => ({
    status: 200,
    body: JSON.stringify([
      { pk: "00000000-0000-4000-8000-000000000001", status: null, merged_list: null, stats: null }
    ])
  }));
  try {
    const run = await run_cron_script("expire-queries", database.port, unasked_ars.host,
      ["--max-expired-percent", "half"]);
    check({ exit_code: run.exit_code, log_lines: read_log_lines(run.stdout), stderr: run.stderr },
      {
        exit_code: 1,
        log_lines: [
          {
            level: 50,
            msg: "query_expire_failed",
            err: { type: "Error", message: "--max-expired-percent must be a number from 0 to 100, but got: half" }
          }
        ],
        stderr: ""
      },
      "exit code and output");
    check(unasked_ars.requests, [], "requests the ARS received");
    check(await read_queries(database.pool),
      [{ pk: "00000000-0000-4000-8000-000000000001", status: "complete", metadata: {}, was_updated: false }],
      "stored queries");
  } finally {
    await unasked_ars.stop();
  }

  console.log("\nmore config arguments than the script accepts fail the run before the ARS is asked");
  await store_queries(database.pool, [
    { pk: "00000000-0000-4000-8000-000000000001", status: "complete", minutes_since_update: 60, metadata: {} }
  ]);
  const unconfigured_ars = await start_fake_ars(async () => ({
    status: 200,
    body: JSON.stringify([
      { pk: "00000000-0000-4000-8000-000000000001", status: null, merged_list: null, stats: null }
    ])
  }));
  try {
    const run = await run_cron_script("expire-queries", database.port, unconfigured_ars.host,
      ["unexpected-argument"]);
    check({ exit_code: run.exit_code, log_lines: read_log_lines(run.stdout), stderr: run.stderr },
      {
        exit_code: 1,
        log_lines: [
          {
            level: 50,
            msg: "query_expire_failed",
            err: { type: "Error", message: "Unsupported number of config file args (3) at startup. Exiting." }
          }
        ],
        stderr: ""
      },
      "exit code and output");
    check(unconfigured_ars.requests, [], "requests the ARS received");
    check(await read_queries(database.pool),
      [{ pk: "00000000-0000-4000-8000-000000000001", status: "complete", metadata: {}, was_updated: false }],
      "stored queries");
  } finally {
    await unconfigured_ars.stop();
  }

  const paged_queries = [];
  const paged_records = [];
  for (let i = 1; i <= 201; i++) {
    const pk = `00000000-0000-4000-8000-${String(i).padStart(12, "0")}`;
    paged_queries.push({ pk: pk, status: "complete", minutes_since_update: 60, metadata: {} });
    paged_records.push({ pk: pk, status: i === 5 || i === 201 ? null : "Done", merged_list: null, stats: null });
  }

  console.log("\nmore than 200 complete queries are asked about in pages of 200");
  await store_queries(database.pool, paged_queries);
  const paged_ars = await start_fake_ars(async () => ({ status: 200, body: JSON.stringify(paged_records) }));
  try {
    const run = await run_cron_script("expire-queries", database.port, paged_ars.host, []);
    const stored = await read_queries(database.pool);
    check({ exit_code: run.exit_code, log_lines: read_log_lines(run.stdout), stderr: run.stderr },
      { exit_code: 0, log_lines: [{ level: 30, msg: "queries_expired", expire_count: 2 }], stderr: "" },
      "exit code and output");
    check(paged_ars.requests.map((request) => request.pks.length), [200, 1],
      "sizes of the requests the ARS received");
    check(new Set(paged_ars.requests.flatMap((request) => request.pks)).size, 201,
      "distinct queries the ARS was asked about");
    check(stored.filter((query) => query.status === "expired"),
      [
        { pk: "00000000-0000-4000-8000-000000000005", status: "expired", metadata: {}, was_updated: true },
        { pk: "00000000-0000-4000-8000-000000000201", status: "expired", metadata: {}, was_updated: true }
      ],
      "expired queries");
    check(stored.filter((query) => query.status === "complete" && !query.was_updated).length, 199,
      "queries left complete and untouched");
  } finally {
    await paged_ars.stop();
  }

  console.log("\nan ARS that fails on the second page expires no query, not even one from the first page");
  await store_queries(database.pool, paged_queries);
  let answer_count = 0;
  const failing_ars = await start_fake_ars(async () => {
    answer_count += 1;
    return answer_count === 1
      ? { status: 200, body: JSON.stringify(paged_records) }
      : { status: 500, body: "{\"detail\": \"Internal Server Error\"}" };
  });
  try {
    const run = await run_cron_script("expire-queries", database.port, failing_ars.host, []);
    const stored = await read_queries(database.pool);
    check(
      {
        exit_code: run.exit_code,
        log_lines: read_log_lines(run.stdout),
        stderr: run.stderr
      },
      {
        exit_code: 1,
        log_lines: [
          {
            level: 50,
            msg: "query_expire_failed",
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
    check(failing_ars.requests.map((request) => request.pks.length), [200, 1],
      "sizes of the requests the ARS received");
    check(stored.filter((query) => query.status === "complete" && !query.was_updated).length, 201,
      "queries left complete and untouched");
  } finally {
    await failing_ars.stop();
  }

  for (const { name, queries, ars_answer, expected } of ars_failure_cases) {
    console.log(`\n${name}`);
    await store_queries(database.pool, queries);
    const ars = await start_fake_ars(async () => ars_answer);
    try {
      const run = await run_cron_script("expire-queries", database.port, ars.host, []);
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

  console.log("\nan ARS that refuses the connection fails the run and expires no query");
  await store_queries(database.pool, [
    { pk: "00000000-0000-4000-8000-000000000001", status: "complete", minutes_since_update: 60, metadata: {} }
  ]);
  const stopped_ars = await start_fake_ars(async () => ({ status: 200, body: "[]" }));
  await stopped_ars.stop();
  const refused_run = await run_cron_script("expire-queries", database.port, stopped_ars.host, []);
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
          msg: "query_expire_failed",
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
    [{ pk: "00000000-0000-4000-8000-000000000001", status: "complete", metadata: {}, was_updated: false }],
    "stored queries");

  console.log("\na query that stops being complete while the ARS is answering is not expired");
  await store_queries(database.pool, [
    { pk: "00000000-0000-4000-8000-000000000001", status: "complete", minutes_since_update: 60, metadata: {} }
  ]);
  const racing_ars = await start_fake_ars(async () => {
    await database.pool.query(`
      UPDATE queries
      SET status = 'error'
      WHERE pk = '00000000-0000-4000-8000-000000000001';`);
    return {
      status: 200,
      body: JSON.stringify([
        { pk: "00000000-0000-4000-8000-000000000001", status: null, merged_list: null, stats: null }
      ])
    };
  });
  try {
    const run = await run_cron_script("expire-queries", database.port, racing_ars.host, []);
    check({ exit_code: run.exit_code, log_lines: read_log_lines(run.stdout), stderr: run.stderr },
      { exit_code: 0, log_lines: [{ level: 30, msg: "queries_expired", expire_count: 0 }], stderr: "" },
      "exit code and output");
    check(racing_ars.requests,
      [{ method: "POST", path: "/ars/api/get_status", pks: ["00000000-0000-4000-8000-000000000001"] }],
      "requests the ARS received");
    check(await read_queries(database.pool),
      [{ pk: "00000000-0000-4000-8000-000000000001", status: "error", metadata: {}, was_updated: false }],
      "stored queries");
  } finally {
    await racing_ars.stop();
  }

  console.log("\nan unreachable database fails the run before the ARS is asked");
  const idle_ars = await start_fake_ars(async () => ({ status: 200, body: "[]" }));
  try {
    const run = await run_cron_script("expire-queries", "1", idle_ars.host, []);
    check(
      {
        exit_code: run.exit_code,
        failure_lines: read_log_lines(run.stdout).filter((line) => line.msg === "query_expire_failed"),
        stderr: run.stderr
      },
      {
        exit_code: 1,
        failure_lines: [
          {
            level: 50,
            msg: "query_expire_failed",
            err: { type: "Error", message: "connect ECONNREFUSED 127.0.0.1:1" }
          }
        ],
        stderr: ""
      },
      "exit code and failure output");
    check(idle_ars.requests, [], "requests the ARS received");
  } finally {
    await idle_ars.stop();
  }

  console.log("\na config that sets the log level to error leaves a successful run without output");
  await store_queries(database.pool, []);
  const quiet_ars = await start_fake_ars(async () => ({ status: 200, body: "[]" }));
  try {
    const run = await run_cron_script("expire-queries", database.port, quiet_ars.host, [], { log_level: "error" });
    check({ exit_code: run.exit_code, log_lines: read_log_lines(run.stdout), stderr: run.stderr },
      { exit_code: 0, log_lines: [], stderr: "" },
      "exit code and output");
  } finally {
    await quiet_ars.stop();
  }
} catch (err) {
  fail(`unexpected error: ${err.stack}`);
} finally {
  if (database !== null) await database.stop();
}

finish();
