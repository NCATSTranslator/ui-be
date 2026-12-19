import { isDeepStrictEqual } from "node:util";
import { randomUUID } from "node:crypto";
import { createHarness } from "#test/lib/api-harness.mjs";
import { connect_test_db, create_test_user } from "#test/lib/db-harness.mjs";
import { pgExec } from "#lib/postgres_preamble.mjs";
import { QueryStorePostgres } from "#store/QueryStorePostgres.mjs";

const { ok, fail, finish } = createHarness();
const { pool } = await connect_test_db();
const store = new QueryStorePostgres(pool);

console.log("# QueryStorePostgres");
try {
  const user = await create_test_user(pool);
  const old_unowned_pk = randomUUID();
  const recent_unowned_pk = randomUUID();
  const old_owned_pk = randomUUID();

  await pgExec(pool,
    "INSERT INTO queries (pk, time_created) VALUES ($1, NOW() - INTERVAL '31 days')", [old_unowned_pk]);
  await pgExec(pool,
    "INSERT INTO queries (pk, time_created) VALUES ($1, NOW() - INTERVAL '29 days')", [recent_unowned_pk]);
  const old_owned = await pgExec(pool,
    "INSERT INTO queries (pk, time_created) VALUES ($1, NOW() - INTERVAL '31 days') RETURNING id", [old_owned_pk]);
  await pgExec(pool, "INSERT INTO query_to_user (qid, uid) VALUES ($1, $2)", [old_owned.rows[0].id, user.id]);

  ok((await store.retrieveQueryByPk(old_unowned_pk))?.pk === old_unowned_pk,
    "an unowned query older than 30 days is stored before the purge");

  const delete_count = await store.delete_unowned_queries();
  ok(delete_count >= 1,
    "the purge reports the rows it deleted");
  ok((await store.retrieveQueryByPk(old_unowned_pk)) === null,
    "an unowned query older than 30 days is deleted");
  ok((await store.retrieveQueryByPk(recent_unowned_pk))?.pk === recent_unowned_pk,
    "an unowned query newer than 30 days is kept");
  ok((await store.retrieveQueryByPk(old_owned_pk))?.pk === old_owned_pk,
    "an owned query older than 30 days is kept");

  const stale_pk = randomUUID();
  const touched_pk = randomUUID();
  const finished_pk = randomUUID();
  await pgExec(pool,
    "INSERT INTO queries (pk, status, time_updated, metadata) VALUES ($1, 'running', NOW() - INTERVAL '5 minutes', $2)",
    [stale_pk, { aras: ["ara-a"] }]);
  await pgExec(pool,
    "INSERT INTO queries (pk, status, time_updated, metadata) VALUES ($1, 'running', NOW(), $2)",
    [touched_pk, { aras: ["ara-a"] }]);
  await pgExec(pool,
    "INSERT INTO queries (pk, status, time_updated, metadata) VALUES ($1, 'complete', NOW() - INTERVAL '5 minutes', $2)",
    [finished_pk, { aras: ["ara-a"] }]);

  const stale_pks = (await store.get_stale_queries()).map((query) => query.pk);
  ok(isDeepStrictEqual(
      [stale_pks.includes(stale_pk), stale_pks.includes(touched_pk), stale_pks.includes(finished_pk)],
      [true, false, false]),
    "only a running query that has not been updated for 2 minutes is stale");

  const update_count = await store.UNSAFE_update_stale_queries([
    { pk: stale_pk, status: "complete", metadata: { aras: ["ara-b"] } },
    { pk: touched_pk, status: "complete", metadata: { aras: ["ara-b"] } },
    { pk: finished_pk, status: "error", metadata: { aras: ["ara-b"] } }
  ]);
  ok(update_count === 1,
    "the stale update reports only the rows it wrote");
  const stored_stale = await store.retrieveQueryByPk(stale_pk);
  ok(stored_stale.status === "complete" && isDeepStrictEqual(stored_stale.metadata, { aras: ["ara-b"] }),
    "a query that is still stale is written");
  const stored_touched = await store.retrieveQueryByPk(touched_pk);
  ok(stored_touched.status === "running" && isDeepStrictEqual(stored_touched.metadata, { aras: ["ara-a"] }),
    "a running query that was updated after it was read is not overwritten");
  const stored_finished = await store.retrieveQueryByPk(finished_pk);
  ok(stored_finished.status === "complete" && isDeepStrictEqual(stored_finished.metadata, { aras: ["ara-a"] }),
    "a query that finished after it was read is not overwritten");

  const silent_pk = randomUUID();
  const active_pk = randomUUID();
  const done_pk = randomUUID();
  await pgExec(pool,
    "INSERT INTO queries (pk, status, time_updated, metadata) VALUES ($1, 'running', NOW() - INTERVAL '6 minutes', $2)",
    [silent_pk, { aras: ["ara-a"] }]);
  await pgExec(pool,
    "INSERT INTO queries (pk, status, time_updated, metadata) VALUES ($1, 'running', NOW() - INTERVAL '4 minutes', $2)",
    [active_pk, { aras: ["ara-a"] }]);
  await pgExec(pool,
    "INSERT INTO queries (pk, status, time_updated, metadata) VALUES ($1, 'complete', NOW() - INTERVAL '6 minutes', $2)",
    [done_pk, { aras: ["ara-a"] }]);

  const timeout_count = await store.time_out_queries();
  ok(timeout_count >= 1,
    "the timeout reports the rows it wrote");
  const stored_silent = await store.retrieveQueryByPk(silent_pk);
  ok(stored_silent.status === "error"
      && isDeepStrictEqual(stored_silent.metadata, { aras: ["ara-a"], error_details: { reason: "timeout" } }),
    "a running query that has not been updated for 5 minutes becomes an error with the reason recorded");
  ok(Date.now() - stored_silent.time_updated.getTime() < 60 * 1000,
    "a timed out query is marked as updated now");
  const stored_active = await store.retrieveQueryByPk(active_pk);
  ok(stored_active.status === "running" && isDeepStrictEqual(stored_active.metadata, { aras: ["ara-a"] }),
    "a running query that was updated within 5 minutes is not timed out");
  const stored_done = await store.retrieveQueryByPk(done_pk);
  ok(stored_done.status === "complete" && isDeepStrictEqual(stored_done.metadata, { aras: ["ara-a"] }),
    "a complete query is not timed out");

  const first_complete_pk = randomUUID();
  const running_pk = randomUUID();
  const error_pk = randomUUID();
  const second_complete_pk = randomUUID();
  const third_complete_pk = randomUUID();
  const first_complete = await pgExec(pool,
    "INSERT INTO queries (pk, status) VALUES ($1, 'complete') RETURNING id", [first_complete_pk]);
  await pgExec(pool, "INSERT INTO queries (pk, status) VALUES ($1, 'running')", [running_pk]);
  const error = await pgExec(pool,
    "INSERT INTO queries (pk, status) VALUES ($1, 'error') RETURNING id", [error_pk]);
  const second_complete = await pgExec(pool,
    "INSERT INTO queries (pk, status) VALUES ($1, 'complete') RETURNING id", [second_complete_pk]);
  const third_complete = await pgExec(pool,
    "INSERT INTO queries (pk, status) VALUES ($1, 'complete') RETURNING id", [third_complete_pk]);
  const first_id = first_complete.rows[0].id;
  const second_id = second_complete.rows[0].id;
  const third_id = third_complete.rows[0].id;
  const error_id = error.rows[0].id;

  ok(isDeepStrictEqual(await store.get_query_ids_by_status("complete", first_id - 1, 2),
      [{ id: first_id, pk: first_complete_pk }, { id: second_id, pk: second_complete_pk }]),
    "a page holds only queries with the given status after the given id, in id order, up to the limit");
  ok(isDeepStrictEqual(await store.get_query_ids_by_status("complete", second_id, 2),
      [{ id: third_id, pk: third_complete_pk }]),
    "the next page starts after the last id of the previous page");
  ok(isDeepStrictEqual(await store.get_query_ids_by_status("complete", third_id, 2), []),
    "the page after the last query with the given status is empty");
  ok(isDeepStrictEqual(await store.get_query_ids_by_status("error", first_id - 1, 2),
      [{ id: error_id, pk: error_pk }]),
    "a page for another status holds only the queries with that status");

  const set_count = await store.set_query_status([first_complete_pk, running_pk, error_pk], "complete", "expired");
  ok(set_count === 1,
    "only the given query that has the status to change from is written");
  const stored_expired = await store.retrieveQueryByPk(first_complete_pk);
  ok(stored_expired.status === "expired" && Date.now() - stored_expired.time_updated.getTime() < 60 * 1000,
    "a given query with the status to change from gets the new status and is marked as updated now");
  ok(isDeepStrictEqual(
      [(await store.retrieveQueryByPk(running_pk)).status, (await store.retrieveQueryByPk(error_pk)).status,
       (await store.retrieveQueryByPk(second_complete_pk)).status],
      ["running", "error", "complete"]),
    "a given query with another status, and a query that was not given, keep their status");
  ok(isDeepStrictEqual(await store.get_query_ids_by_status("complete", first_id - 1, 2),
      [{ id: second_id, pk: second_complete_pk }, { id: third_id, pk: third_complete_pk }]),
    "a query whose status was changed is no longer among the queries with the old status");

  let duplicate_error_code = null;
  try {
    await pgExec(pool, "INSERT INTO queries (pk) VALUES ($1)", [old_owned_pk]);
  } catch (err) {
    duplicate_error_code = err.code;
  }
  ok(duplicate_error_code === "23505",
    "a second query with the same pk is rejected");
} catch (err) {
  fail(`unexpected error: ${err.stack}`);
}

await pool.end();
finish();
