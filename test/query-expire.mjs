export { test_query_expire }

import * as ast from 'node:assert';
import { main, _parse_max_expired_percent } from '../utilities/node/expire-queries.mjs';

const _UNUSED_HTTP_META = null;

function make_mock_services({ complete_queries, ars_records }) {
  const calls = { pages: [], requested_pks: [], status_changes: [], steps: [] };
  const translator_service = {
    async get_notification_statuses(pks) {
      calls.requested_pks.push(pks);
      calls.steps.push('ask');
      return [_UNUSED_HTTP_META, ars_records.filter((record) => pks.includes(record.pk))];
    }
  };
  const query_service = {
    async get_query_ids_by_status(status, after_id, limit) {
      calls.pages.push({ status: status, after_id: after_id, limit: limit });
      return complete_queries.filter((query) => query.id > after_id).slice(0, limit);
    },
    async set_query_status(pks, from_status, to_status) {
      calls.status_changes.push({ pks: pks, from_status: from_status, to_status: to_status });
      calls.steps.push('set');
      return pks.length;
    }
  };
  return { translator_service: translator_service, query_service: query_service, calls: calls };
}

async function test_no_complete_queries_skips_the_ars() {
  const { translator_service, query_service, calls } = make_mock_services({ complete_queries: [], ars_records: [] });
  const expire_count = await main(translator_service, query_service, 50);

  ast.strictEqual(expire_count, 0, 'a run with no complete queries must expire nothing');
  ast.deepStrictEqual(calls.pages, [{ status: 'complete', after_id: 0, limit: 200 }],
    'the run must ask for the first page of complete queries');
  ast.deepStrictEqual(calls.requested_pks, [], 'a run with no complete queries must not ask the ARS anything');
  ast.deepStrictEqual(calls.status_changes, [], 'a run with no complete queries must not write anything');
}

async function test_query_the_ars_has_no_record_of_is_expired() {
  const { translator_service, query_service, calls } = make_mock_services({
    complete_queries: [{ id: 1, pk: 'pk-1' }, { id: 2, pk: 'pk-2' }],
    ars_records: [
      { pk: 'pk-1', status: null, merged_list: null, stats: null },
      { pk: 'pk-2', status: 'Done', merged_list: [['mv-1', 'ara-a']], stats: null }
    ]
  });
  const expire_count = await main(translator_service, query_service, 50);

  ast.strictEqual(expire_count, 1, 'only the query the ARS has no record of must be counted');
  ast.deepStrictEqual(calls.requested_pks, [['pk-1', 'pk-2']], 'the ARS must be asked about every complete query');
  ast.deepStrictEqual(calls.status_changes, [{ pks: ['pk-1'], from_status: 'complete', to_status: 'expired' }],
    'only the query the ARS has no record of must be changed from complete to expired');
}

async function test_query_the_ars_still_knows_is_kept() {
  const { translator_service, query_service, calls } = make_mock_services({
    complete_queries: [{ id: 1, pk: 'pk-1' }, { id: 2, pk: 'pk-2' }, { id: 3, pk: 'pk-3' }, { id: 4, pk: 'pk-4' }],
    ars_records: [
      { pk: 'pk-1', status: 'Done', merged_list: [['mv-1', 'ara-a']], stats: null },
      { pk: 'pk-2', status: 'Running', merged_list: null, stats: null },
      { pk: 'pk-3', status: 'Queued', merged_list: null, stats: null }
    ]
  });
  const expire_count = await main(translator_service, query_service, 50);

  ast.strictEqual(expire_count, 0,
    'a query with any ARS status, or one the ARS sent no record for, must not be counted as expired');
  ast.deepStrictEqual(calls.status_changes, [], 'a run that found no expired query must not write anything');
}

async function test_complete_queries_are_walked_in_pages_before_anything_is_written() {
  const complete_queries = [];
  const ars_records = [];
  for (let i = 1; i <= 450; i++) {
    complete_queries.push({ id: i, pk: `pk-${i}` });
    ars_records.push({ pk: `pk-${i}`, status: (i === 1 || i === 450) ? null : 'Done', merged_list: null, stats: null });
  }
  const { translator_service, query_service, calls } = make_mock_services({
    complete_queries: complete_queries,
    ars_records: ars_records
  });
  const expire_count = await main(translator_service, query_service, 50);

  ast.strictEqual(expire_count, 2, 'the expired queries of every page must be counted');
  ast.deepStrictEqual(calls.pages.map((page) => page.after_id), [0, 200, 400, 450],
    'each page must start after the last id of the previous page, until a page is empty');
  ast.deepStrictEqual(calls.requested_pks.map((pks) => pks.length), [200, 200, 50],
    'the ARS must be asked about at most 200 pks at a time');
  ast.deepStrictEqual(calls.status_changes, [{ pks: ['pk-1', 'pk-450'], from_status: 'complete', to_status: 'expired' }],
    'the expired queries of every page must be written together');
  ast.deepStrictEqual(calls.steps, ['ask', 'ask', 'ask', 'set'],
    'nothing must be written until the ARS has been asked about every page');
}

async function test_run_is_refused_when_more_than_the_limit_are_expired() {
  const { translator_service, query_service, calls } = make_mock_services({
    complete_queries: [
      { id: 1, pk: 'pk-1' }, { id: 2, pk: 'pk-2' }, { id: 3, pk: 'pk-3' }, { id: 4, pk: 'pk-4' }, { id: 5, pk: 'pk-5' },
      { id: 6, pk: 'pk-6' }, { id: 7, pk: 'pk-7' }, { id: 8, pk: 'pk-8' }, { id: 9, pk: 'pk-9' }, { id: 10, pk: 'pk-10' }
    ],
    ars_records: [
      { pk: 'pk-1', status: null, merged_list: null, stats: null },
      { pk: 'pk-2', status: null, merged_list: null, stats: null },
      { pk: 'pk-3', status: null, merged_list: null, stats: null },
      { pk: 'pk-4', status: null, merged_list: null, stats: null },
      { pk: 'pk-5', status: null, merged_list: null, stats: null },
      { pk: 'pk-6', status: null, merged_list: null, stats: null },
      { pk: 'pk-7', status: 'Done', merged_list: null, stats: null },
      { pk: 'pk-8', status: 'Done', merged_list: null, stats: null },
      { pk: 'pk-9', status: 'Done', merged_list: null, stats: null },
      { pk: 'pk-10', status: 'Done', merged_list: null, stats: null }
    ]
  });

  await ast.rejects(main(translator_service, query_service, 50),
    { message: 'The ARS has no record of 6 of 10 complete queries, which is over the limit of 50%. No query was expired.' },
    'a run where 6 of 10 queries are expired must be refused at a limit of 50%');
  ast.deepStrictEqual(calls.status_changes, [], 'a refused run must not write anything');
}

async function test_run_is_allowed_when_exactly_the_limit_are_expired() {
  const { translator_service, query_service, calls } = make_mock_services({
    complete_queries: [
      { id: 1, pk: 'pk-1' }, { id: 2, pk: 'pk-2' }, { id: 3, pk: 'pk-3' }, { id: 4, pk: 'pk-4' }, { id: 5, pk: 'pk-5' },
      { id: 6, pk: 'pk-6' }, { id: 7, pk: 'pk-7' }, { id: 8, pk: 'pk-8' }, { id: 9, pk: 'pk-9' }, { id: 10, pk: 'pk-10' }
    ],
    ars_records: [
      { pk: 'pk-1', status: null, merged_list: null, stats: null },
      { pk: 'pk-2', status: null, merged_list: null, stats: null },
      { pk: 'pk-3', status: null, merged_list: null, stats: null },
      { pk: 'pk-4', status: null, merged_list: null, stats: null },
      { pk: 'pk-5', status: null, merged_list: null, stats: null },
      { pk: 'pk-6', status: 'Done', merged_list: null, stats: null },
      { pk: 'pk-7', status: 'Done', merged_list: null, stats: null },
      { pk: 'pk-8', status: 'Done', merged_list: null, stats: null },
      { pk: 'pk-9', status: 'Done', merged_list: null, stats: null },
      { pk: 'pk-10', status: 'Done', merged_list: null, stats: null }
    ]
  });
  const expire_count = await main(translator_service, query_service, 50);

  ast.strictEqual(expire_count, 5, 'a run where 5 of 10 queries are expired must go ahead at a limit of 50%');
  ast.deepStrictEqual(calls.status_changes,
    [{ pks: ['pk-1', 'pk-2', 'pk-3', 'pk-4', 'pk-5'], from_status: 'complete', to_status: 'expired' }],
    'a run at exactly the limit must expire the queries the ARS has no record of');
}

async function test_run_is_never_refused_at_a_limit_of_100_percent() {
  const { translator_service, query_service, calls } = make_mock_services({
    complete_queries: [
      { id: 1, pk: 'pk-1' }, { id: 2, pk: 'pk-2' }, { id: 3, pk: 'pk-3' }, { id: 4, pk: 'pk-4' }, { id: 5, pk: 'pk-5' },
      { id: 6, pk: 'pk-6' }, { id: 7, pk: 'pk-7' }, { id: 8, pk: 'pk-8' }, { id: 9, pk: 'pk-9' }, { id: 10, pk: 'pk-10' }
    ],
    ars_records: [
      { pk: 'pk-1', status: null, merged_list: null, stats: null },
      { pk: 'pk-2', status: null, merged_list: null, stats: null },
      { pk: 'pk-3', status: null, merged_list: null, stats: null },
      { pk: 'pk-4', status: null, merged_list: null, stats: null },
      { pk: 'pk-5', status: null, merged_list: null, stats: null },
      { pk: 'pk-6', status: null, merged_list: null, stats: null },
      { pk: 'pk-7', status: null, merged_list: null, stats: null },
      { pk: 'pk-8', status: null, merged_list: null, stats: null },
      { pk: 'pk-9', status: null, merged_list: null, stats: null },
      { pk: 'pk-10', status: null, merged_list: null, stats: null }
    ]
  });
  const expire_count = await main(translator_service, query_service, 100);

  ast.strictEqual(expire_count, 10, 'a run where every query is expired must go ahead at a limit of 100%');
  ast.deepStrictEqual(calls.status_changes, [{
    pks: ['pk-1', 'pk-2', 'pk-3', 'pk-4', 'pk-5', 'pk-6', 'pk-7', 'pk-8', 'pk-9', 'pk-10'],
    from_status: 'complete',
    to_status: 'expired'
  }], 'a run at a limit of 100% must expire every query the ARS has no record of');
}

async function test_run_is_not_refused_when_fewer_than_10_queries_were_answered() {
  const { translator_service, query_service, calls } = make_mock_services({
    complete_queries: [
      { id: 1, pk: 'pk-1' }, { id: 2, pk: 'pk-2' }, { id: 3, pk: 'pk-3' }, { id: 4, pk: 'pk-4' }, { id: 5, pk: 'pk-5' },
      { id: 6, pk: 'pk-6' }, { id: 7, pk: 'pk-7' }, { id: 8, pk: 'pk-8' }, { id: 9, pk: 'pk-9' }, { id: 10, pk: 'pk-10' }
    ],
    ars_records: [
      { pk: 'pk-1', status: null, merged_list: null, stats: null },
      { pk: 'pk-2', status: null, merged_list: null, stats: null },
      { pk: 'pk-3', status: null, merged_list: null, stats: null },
      { pk: 'pk-4', status: null, merged_list: null, stats: null },
      { pk: 'pk-5', status: null, merged_list: null, stats: null },
      { pk: 'pk-6', status: null, merged_list: null, stats: null },
      { pk: 'pk-7', status: null, merged_list: null, stats: null },
      { pk: 'pk-8', status: null, merged_list: null, stats: null },
      { pk: 'pk-9', status: null, merged_list: null, stats: null }
    ]
  });
  const expire_count = await main(translator_service, query_service, 50);

  ast.strictEqual(expire_count, 9,
    'a run with 9 answers must go ahead even when all 9 are expired, because a query the ARS sent no record for is not an answer');
  ast.deepStrictEqual(calls.status_changes, [{
    pks: ['pk-1', 'pk-2', 'pk-3', 'pk-4', 'pk-5', 'pk-6', 'pk-7', 'pk-8', 'pk-9'],
    from_status: 'complete',
    to_status: 'expired'
  }], 'a run below the minimum number of answers must expire the queries the ARS has no record of');
}

function test_max_expired_percent_must_be_a_number_from_0_to_100() {
  ast.strictEqual(_parse_max_expired_percent('0'), 0, 'a limit of 0 must be accepted');
  ast.strictEqual(_parse_max_expired_percent('50'), 50, 'a whole number limit must be accepted');
  ast.strictEqual(_parse_max_expired_percent('12.5'), 12.5, 'a fractional limit must be accepted');
  ast.strictEqual(_parse_max_expired_percent('100'), 100, 'a limit of 100 must be accepted');
  ast.throws(() => _parse_max_expired_percent('101'),
    { message: '--max-expired-percent must be a number from 0 to 100, but got: 101' },
    'a limit over 100 must be rejected');
  ast.throws(() => _parse_max_expired_percent('-1'),
    { message: '--max-expired-percent must be a number from 0 to 100, but got: -1' },
    'a negative limit must be rejected');
  ast.throws(() => _parse_max_expired_percent('50%'),
    { message: '--max-expired-percent must be a number from 0 to 100, but got: 50%' },
    'a limit with a percent sign must be rejected');
  ast.throws(() => _parse_max_expired_percent('half'),
    { message: '--max-expired-percent must be a number from 0 to 100, but got: half' },
    'a limit that is not a number must be rejected');
  ast.throws(() => _parse_max_expired_percent(''),
    { message: '--max-expired-percent must be a number from 0 to 100, but got: ' },
    'an empty limit must be rejected');
}

async function test_query_expire() {
  await test_no_complete_queries_skips_the_ars();
  await test_query_the_ars_has_no_record_of_is_expired();
  await test_query_the_ars_still_knows_is_kept();
  await test_complete_queries_are_walked_in_pages_before_anything_is_written();
  await test_run_is_refused_when_more_than_the_limit_are_expired();
  await test_run_is_allowed_when_exactly_the_limit_are_expired();
  await test_run_is_never_refused_at_a_limit_of_100_percent();
  await test_run_is_not_refused_when_fewer_than_10_queries_were_answered();
  test_max_expired_percent_must_be_a_number_from_0_to_100();
}
