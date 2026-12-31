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
    script_args: [],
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
    script_args: [],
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
    script_args: [],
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
    script_args: [],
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
    script_args: [],
    expected: {
      run: { exit_code: 0, stdout: "Expired 0 queries\n", stderr: "" },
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
        stdout: "",
        stderr: "Error occurred: Error: The ARS has no record of 6 of 10 complete queries, "
          + "which is over the limit of 50%. No query was expired.\n"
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
      run: { exit_code: 0, stdout: "Expired 5 queries\n", stderr: "" },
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
      run: { exit_code: 0, stdout: "Expired 9 queries\n", stderr: "" },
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
      run: { exit_code: 0, stdout: "Expired 9 queries\n", stderr: "" },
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
      run: { exit_code: 0, stdout: "Expired 10 queries\n", stderr: "" },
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
        stdout: "",
        stderr: "Error occurred: Error: The ARS has no record of 1 of 10 complete queries, "
          + "which is over the limit of 0%. No query was expired.\n"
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
      check(run, expected.run, "exit code and output");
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
    check(
      {
        exit_code: run.exit_code,
        stdout: run.stdout,
        has_error_message: run.stderr.includes(
          "Error: --max-expired-percent must be a number from 0 to 100, but got: half\n")
      },
      { exit_code: 1, stdout: "", has_error_message: true },
      "exit code and output");
    check(unasked_ars.requests, [], "requests the ARS received");
    check(await read_queries(database.pool),
      [{ pk: "00000000-0000-4000-8000-000000000001", status: "complete", metadata: {}, was_updated: false }],
      "stored queries");
  } finally {
    await unasked_ars.stop();
  }
} catch (err) {
  fail(`unexpected error: ${err.stack}`);
} finally {
  if (database !== null) await database.stop();
}

finish();
