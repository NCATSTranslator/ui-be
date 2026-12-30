import { isDeepStrictEqual } from "node:util";
import { createHarness } from "#test/lib/api-harness.mjs";
import { run_cron_script, start_fake_ars, start_scratch_database } from "#test/lib/e2e-harness.mjs";

const { ok, fail, finish } = createHarness();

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
let ars = null;
try {
  database = await start_scratch_database();
  ars = await start_fake_ars([
    {
      pk: "11111111-1111-4111-8111-111111111111",
      status: "Done",
      merged_list: [["mv-2", "ara-b"], ["mv-1", "ara-a"]],
      stats: { results: 7, auxiliary_graphs: 3 }
    }
  ]);
  await database.pool.query(`
    INSERT INTO queries (pk, status, time_updated, metadata)
    VALUES ('11111111-1111-4111-8111-111111111111', 'running', NOW() - INTERVAL '3 minutes', '{"aras": ["ara-a"]}');`);

  const run = await run_cron_script("reconcile-query-state", database.port, ars.host);
  const stored = await database.pool.query(`
    SELECT pk, status, metadata, time_updated > NOW() - INTERVAL '1 minute' AS was_updated
    FROM queries
    ORDER BY pk;`);

  check(run, { exit_code: 0, stdout: "Updated 1 rows\n", stderr: "" },
    "a run that completes one query succeeds and reports one update");
  check(ars.requests,
    [{ method: "POST", path: "/ars/api/get_status", pks: ["11111111-1111-4111-8111-111111111111"] }],
    "the ARS is asked once about the stale query");
  check(stored.rows,
    [{
      pk: "11111111-1111-4111-8111-111111111111",
      status: "complete",
      metadata: { aras: ["ara-a", "ara-b"], stats: { result_count: 7, aux_graph_count: 3 } },
      was_updated: true
    }],
    "a stale running query the ARS reports as done is completed with its ARAs and counts");
} catch (err) {
  fail(`unexpected error: ${err.stack}`);
} finally {
  if (ars !== null) await ars.stop();
  if (database !== null) await database.stop();
}

finish();
