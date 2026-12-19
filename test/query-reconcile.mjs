export { test_query_reconcile }

import * as ast from 'node:assert';
import { main } from '../utilities/node/reconcile-query-state.mjs';

const _UNUSED_HTTP_META = null;

function make_mock_services({ stale_queries, ars_records, timeout_count = 0 }) {
  const calls = { requested_pks: [], updates: [], written_stats: [], steps: [] };
  const translator_service = {
    async get_notification_statuses(pks) {
      calls.requested_pks.push(pks);
      calls.steps.push('ask');
      return [_UNUSED_HTTP_META, ars_records.filter((record) => pks.includes(record.pk))];
    }
  };
  const query_service = {
    async get_stale_queries() { return stale_queries; },
    async UNSAFE_update_stale_queries(queries) {
      calls.updates.push(queries.map((query) => ({
        pk: query.pk,
        status: query.status,
        aras: query.metadata.aras
      })));
      calls.written_stats.push(queries.map((query) => query.metadata.stats));
      calls.steps.push('update');
      return queries.length;
    },
    async time_out_queries() {
      calls.steps.push('time_out');
      return timeout_count;
    }
  };
  return { translator_service: translator_service, query_service: query_service, calls: calls };
}

async function test_no_stale_queries_skips_the_ars() {
  const { translator_service, query_service, calls } = make_mock_services({ stale_queries: [], ars_records: [] });
  const counts = await main(translator_service, query_service);

  ast.deepStrictEqual(counts, { update_count: 0, timeout_count: 0 },
    'a run with no stale queries must report no changes');
  ast.deepStrictEqual(calls.requested_pks, [], 'a run with no stale queries must not ask the ARS anything');
}

async function test_unchanged_running_query_is_left_alone() {
  const { translator_service, query_service, calls } = make_mock_services({
    stale_queries: [{ pk: 'pk-1', status: 'running', metadata: { aras: ['ara-a'] } }],
    ars_records: [{ pk: 'pk-1', status: 'Running', merged_list: [['mv-1', 'ara-a']] }]
  });
  const counts = await main(translator_service, query_service);

  ast.deepStrictEqual(counts, { update_count: 0, timeout_count: 0 },
    'a query the ARS still reports as running with the same ARAs must not count as a change');
  ast.deepStrictEqual(calls.requested_pks, [['pk-1']], 'the ARS must be asked about the stale pk');
  ast.deepStrictEqual(calls.updates, [], 'an unchanged running query must not be written');
}

async function test_running_query_gains_new_aras() {
  const { translator_service, query_service, calls } = make_mock_services({
    stale_queries: [{ pk: 'pk-1', status: 'running', metadata: { aras: ['ara-a'] } }],
    ars_records: [{ pk: 'pk-1', status: 'Running', merged_list: [['mv-1', 'ara-a'], ['mv-2', 'ara-b']] }]
  });
  const counts = await main(translator_service, query_service);

  ast.deepStrictEqual(counts, { update_count: 1, timeout_count: 0 },
    'a running query with a new ARA must count as one update');
  ast.deepStrictEqual(calls.updates, [[{ pk: 'pk-1', status: 'running', aras: ['ara-b', 'ara-a'] }]],
    'a running query must be written with the ARAs the ARS has merged, newest first');
}

async function test_merged_list_that_did_not_grow_leaves_the_aras_alone() {
  const { translator_service, query_service, calls } = make_mock_services({
    stale_queries: [
      { pk: 'pk-1', status: 'running', metadata: { aras: ['ara-b', 'ara-a'] } },
      { pk: 'pk-2', status: 'running', metadata: { aras: ['ara-b', 'ara-a'] } },
      { pk: 'pk-3', status: 'running', metadata: { aras: ['ara-b', 'ara-a'] } }
    ],
    ars_records: [
      { pk: 'pk-1', status: 'Running', merged_list: [['mv-1', 'ara-a']] },
      { pk: 'pk-2', status: 'Running', merged_list: [['mv-1', 'ara-b'], ['mv-2', 'ara-a']] },
      { pk: 'pk-3', status: 'Done', merged_list: [['mv-1', 'ara-a']] }
    ]
  });
  const counts = await main(translator_service, query_service);

  ast.deepStrictEqual(counts, { update_count: 1, timeout_count: 0 },
    'a merged list that is shorter or in a different order must not count as a change');
  ast.deepStrictEqual(calls.updates, [[{ pk: 'pk-3', status: 'complete', aras: ['ara-b', 'ara-a'] }]],
    'a query whose status changed must be written with its existing ARAs when the merged list did not grow');
}

async function test_done_query_is_completed() {
  const { translator_service, query_service, calls } = make_mock_services({
    stale_queries: [{ pk: 'pk-1', status: 'running', metadata: { aras: ['ara-a'] } }],
    ars_records: [{ pk: 'pk-1', status: 'Done', merged_list: [['mv-1', 'ara-a']] }]
  });
  const counts = await main(translator_service, query_service);

  ast.deepStrictEqual(counts, { update_count: 1, timeout_count: 0 },
    'a query the ARS reports as done must count as one update');
  ast.deepStrictEqual(calls.updates, [[{ pk: 'pk-1', status: 'complete', aras: ['ara-a'] }]],
    'a query the ARS reports as done must be written as complete');
}

async function test_written_query_gets_the_ars_counts() {
  const { translator_service, query_service, calls } = make_mock_services({
    stale_queries: [
      { pk: 'pk-1', status: 'running', metadata: { aras: [], stats: { result_count: null, aux_graph_count: null } } },
      { pk: 'pk-2', status: 'running', metadata: { aras: [], stats: { result_count: 3, aux_graph_count: 4 } } }
    ],
    ars_records: [
      { pk: 'pk-1', status: 'Done', merged_list: [['mv-1', 'ara-a']], stats: { results: 7, auxiliary_graphs: 12, knowledge_graph_nodes: 30 } },
      { pk: 'pk-2', status: 'Done', merged_list: [['mv-1', 'ara-a']], stats: null }
    ]
  });
  await main(translator_service, query_service);

  ast.deepStrictEqual(calls.written_stats, [[
    { result_count: 7, aux_graph_count: 12 },
    { result_count: 3, aux_graph_count: 4 }
  ]], 'a query must be written with the counts the ARS reports, and keep its own when the ARS reports none');
}

async function test_errored_query_without_a_merged_list_keeps_its_aras() {
  const { translator_service, query_service, calls } = make_mock_services({
    stale_queries: [{ pk: 'pk-1', status: 'running', metadata: { aras: ['ara-a'] } }],
    ars_records: [{ pk: 'pk-1', status: 'Error', merged_list: null }]
  });
  const counts = await main(translator_service, query_service);

  ast.deepStrictEqual(counts, { update_count: 1, timeout_count: 0 },
    'a query the ARS reports as errored must count as one update');
  ast.deepStrictEqual(calls.updates, [[{ pk: 'pk-1', status: 'error', aras: ['ara-a'] }]],
    'an errored query with no merged list must be written as error with its existing ARAs');
}

async function test_query_without_an_ars_record_is_left_alone() {
  const { translator_service, query_service, calls } = make_mock_services({
    stale_queries: [{ pk: 'pk-1', status: 'running', metadata: { aras: ['ara-a'] } }],
    ars_records: [{ pk: 'pk-1', status: null, merged_list: null }]
  });
  const counts = await main(translator_service, query_service);

  ast.deepStrictEqual(counts, { update_count: 0, timeout_count: 0 },
    'a query the ARS has no record of must not count as a change');
  ast.deepStrictEqual(calls.updates, [], 'a query the ARS has no record of must not be written');
}

async function test_query_with_an_unknown_status_is_left_alone() {
  const { translator_service, query_service, calls } = make_mock_services({
    stale_queries: [{ pk: 'pk-1', status: 'running', metadata: { aras: ['ara-a'] } }],
    ars_records: [{ pk: 'pk-1', status: 'Queued', merged_list: [['mv-1', 'ara-a'], ['mv-2', 'ara-b']] }]
  });
  const counts = await main(translator_service, query_service);

  ast.deepStrictEqual(counts, { update_count: 0, timeout_count: 0 },
    'a query with an unknown ARS status must not count as a change');
  ast.deepStrictEqual(calls.updates, [], 'a query with an unknown ARS status must not be written');
}

async function test_unrequested_pk_is_ignored() {
  const { translator_service, query_service, calls } = make_mock_services({
    stale_queries: [{ pk: 'pk-1', status: 'running', metadata: { aras: ['ara-a'] } }],
    ars_records: []
  });
  translator_service.get_notification_statuses = async () => [_UNUSED_HTTP_META, [
    { pk: 'pk-2', status: null, merged_list: null },
    { pk: 'pk-3', status: 'Done', merged_list: [['mv-1', 'ara-a']] }
  ]];
  const counts = await main(translator_service, query_service);

  ast.deepStrictEqual(counts, { update_count: 0, timeout_count: 0 },
    'records for pks that were not asked about must not count as changes');
  ast.deepStrictEqual(calls.updates, [], 'a pk that was not asked about must not be written');
}

async function test_query_the_ars_sent_no_record_for_is_left_alone() {
  const { translator_service, query_service, calls } = make_mock_services({
    stale_queries: [
      { pk: 'pk-1', status: 'running', metadata: { aras: [] } },
      { pk: 'pk-2', status: 'running', metadata: { aras: [] } }
    ],
    ars_records: [{ pk: 'pk-2', status: 'Done', merged_list: [['mv-1', 'ara-a']] }]
  });
  const logged = [];
  const console_error = console.error;
  console.error = (message) => logged.push(message);
  let counts = null;
  try {
    counts = await main(translator_service, query_service);
  } finally {
    console.error = console_error;
  }

  ast.deepStrictEqual(counts, { update_count: 1, timeout_count: 0 },
    'only the query the ARS answered for must count as a change');
  ast.deepStrictEqual(calls.updates, [[{ pk: 'pk-2', status: 'complete', aras: ['ara-a'] }]],
    'a query the ARS sent no record for must not be written');
  ast.deepStrictEqual(logged, ['ARS sent no record for pk pk-1'],
    'a pk the ARS sent no record for must be logged');
}

async function test_stale_queries_are_asked_about_in_batches() {
  const stale_queries = [];
  const ars_records = [];
  for (let i = 1; i <= 450; i++) {
    stale_queries.push({ pk: `pk-${i}`, status: 'running', metadata: { aras: [] } });
    ars_records.push({ pk: `pk-${i}`, status: 'Done', merged_list: [['mv-1', 'ara-a']] });
  }
  const { translator_service, query_service, calls } = make_mock_services({
    stale_queries: stale_queries,
    ars_records: ars_records
  });
  const counts = await main(translator_service, query_service);

  ast.deepStrictEqual(counts, { update_count: 450, timeout_count: 0 },
    'the updates of every batch must be counted');
  ast.deepStrictEqual(calls.requested_pks.map((pks) => pks.length), [200, 200, 50],
    'the ARS must be asked about at most 200 pks at a time');
  ast.deepStrictEqual(calls.updates.map((queries) => queries.length), [200, 200, 50],
    'the updates must be written one batch at a time');
}

async function test_queries_are_timed_out_after_the_ars_answers_are_written() {
  const { translator_service, query_service, calls } = make_mock_services({
    stale_queries: [{ pk: 'pk-1', status: 'running', metadata: { aras: [] } }],
    ars_records: [{ pk: 'pk-1', status: 'Done', merged_list: [['mv-1', 'ara-a']] }],
    timeout_count: 3
  });
  const counts = await main(translator_service, query_service);

  ast.deepStrictEqual(counts, { update_count: 1, timeout_count: 3 },
    'the queries that timed out must be counted apart from the updates');
  ast.deepStrictEqual(calls.steps, ['ask', 'update', 'time_out'],
    'queries must be timed out only after the answers from the ARS are written');
}

async function test_no_query_is_timed_out_when_the_ars_fails() {
  const { translator_service, query_service, calls } = make_mock_services({
    stale_queries: [{ pk: 'pk-1', status: 'running', metadata: { aras: [] } }],
    ars_records: []
  });
  translator_service.get_notification_statuses = async () => { throw new Error('ARS unreachable'); };

  await ast.rejects(main(translator_service, query_service), { message: 'ARS unreachable' },
    'a failed ARS request must fail the run');
  ast.deepStrictEqual(calls.steps, [], 'no query must be timed out when the ARS could not be asked');
}

async function test_each_query_gets_its_own_outcome() {
  const { translator_service, query_service, calls } = make_mock_services({
    stale_queries: [
      { pk: 'pk-1', status: 'running', metadata: { aras: [] } },
      { pk: 'pk-2', status: 'running', metadata: { aras: ['ara-a'] } },
      { pk: 'pk-3', status: 'running', metadata: { aras: ['ara-a'] } },
      { pk: 'pk-4', status: 'running', metadata: { aras: [] } }
    ],
    ars_records: [
      { pk: 'pk-1', status: 'Done', merged_list: [['mv-1', 'ara-b']] },
      { pk: 'pk-2', status: null, merged_list: null },
      { pk: 'pk-3', status: 'Running', merged_list: [['mv-2', 'ara-a']] },
      { pk: 'pk-4', status: 'Error', merged_list: null }
    ]
  });
  const counts = await main(translator_service, query_service);

  ast.deepStrictEqual(counts, { update_count: 2, timeout_count: 0 },
    'a mixed batch must count only the queries it wrote');
  ast.deepStrictEqual(calls.requested_pks, [['pk-1', 'pk-2', 'pk-3', 'pk-4']],
    'the ARS must be asked about every stale pk in one request');
  ast.deepStrictEqual(calls.updates, [[
    { pk: 'pk-1', status: 'complete', aras: ['ara-b'] },
    { pk: 'pk-4', status: 'error', aras: [] }
  ]], 'only the queries whose state changed must be written, each with its own state');
}

async function test_query_reconcile() {
  await test_no_stale_queries_skips_the_ars();
  await test_unchanged_running_query_is_left_alone();
  await test_running_query_gains_new_aras();
  await test_merged_list_that_did_not_grow_leaves_the_aras_alone();
  await test_done_query_is_completed();
  await test_written_query_gets_the_ars_counts();
  await test_errored_query_without_a_merged_list_keeps_its_aras();
  await test_query_without_an_ars_record_is_left_alone();
  await test_query_with_an_unknown_status_is_left_alone();
  await test_unrequested_pk_is_ignored();
  await test_query_the_ars_sent_no_record_for_is_left_alone();
  await test_stale_queries_are_asked_about_in_batches();
  await test_queries_are_timed_out_after_the_ars_answers_are_written();
  await test_no_query_is_timed_out_when_the_ars_fails();
  await test_each_query_gets_its_own_outcome();
}
