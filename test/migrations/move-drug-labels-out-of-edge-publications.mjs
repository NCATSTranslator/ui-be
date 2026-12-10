export { test_move_drug_labels_out_of_edge_publications }

import * as ast from 'node:assert';
import * as test from "#test/lib/common.mjs";
import { Migration_1796686788078 } from '../../utilities/migrations/1796686788078.move_drug_labels_out_of_edge_publications.mjs';

async function test_move_drug_labels_out_of_edge_publications() {
  await test.module_test({
    "module_path": "../../utilities/migrations/1796686788078.move_drug_labels_out_of_edge_publications.mjs",
    "suite_path": "#test/data/migrations/move-drug-labels-out-of-edge-publications.mjs"
  });
  await test_execute_converts_the_table_batch_by_batch();
  await test_verify_fails_on_an_unconverted_row_in_a_later_batch();
  await test_verify_passes_on_a_converted_table();
}

function make_fixture(rows) {
  const calls = { statements: [], read_params: [], updated_ids: [] };
  const client = {
    async query(sql, params = []) {
      const statement = sql.trim().split(/\s+/)[0];
      calls.statements.push(statement);
      if (statement === 'SELECT') {
        const [after_id, limit] = params;
        calls.read_params.push(params);
        const batch = rows.filter((row) => row.id > after_id).sort((a, b) => a.id - b.id).slice(0, limit);
        return { rows: structuredClone(batch) };
      }
      if (statement === 'UPDATE') {
        const [ids, data] = params;
        calls.updated_ids.push(ids);
        ids.forEach((id, i) => {
          rows.find((row) => row.id === id).data = JSON.parse(data[i]);
        });
      }
      return { rows: [] };
    },
    release() {}
  };
  return { pool: { async connect() { return client; } }, rows: rows, calls: calls };
}

async function test_execute_converts_the_table_batch_by_batch() {
  const { pool, rows, calls } = make_fixture([
    { id: 1, data: { id: 'e1', publications: { trusted: [
      { id: 'PMID:1', support: null, infores: 'infores:semmeddb' },
      { id: 'dailymed:a', support: null, infores: 'infores:multiomics-drugapprovals' }
    ] } } },
    { id: 2, data: { id: 'e2', publications: {}, drug_labels: [{ id: 'dailymed:b', infores: 'infores:multiomics-drugapprovals' }] } },
    { id: 4, data: { id: 'e4', publications: {}, drug_labels: [] } },
    { id: 7, data: { id: 'e7', publications: { trusted: [{ id: 'PMID:7', support: null, infores: 'infores:semmeddb' }] }, drug_labels: [] } },
    { id: 8, data: { id: 'e8', publications: {} } }
  ]);
  const succeeded = await new Migration_1796686788078(pool, 2).execute();

  ast.strictEqual(succeeded, true, 'execute must report success');
  ast.strictEqual(calls.statements[0], 'LOCK', 'the table must be locked before anything is read');
  ast.deepStrictEqual(calls.read_params, [[0, 2], [2, 2], [7, 2], [8, 2]],
    'each read must ask for the next batch after the last id seen, until a read comes back empty');
  ast.deepStrictEqual(calls.updated_ids, [[1], [8]],
    'each batch must write only its changed rows, and a batch with none must not write');
  ast.deepStrictEqual(rows, [
    { id: 1, data: {
      id: 'e1',
      publications: { trusted: [{ id: 'PMID:1', support: null, infores: 'infores:semmeddb' }] },
      drug_labels: [{ id: 'dailymed:a', infores: 'infores:multiomics-drugapprovals' }]
    } },
    { id: 2, data: { id: 'e2', publications: {}, drug_labels: [{ id: 'dailymed:b', infores: 'infores:multiomics-drugapprovals' }] } },
    { id: 4, data: { id: 'e4', publications: {}, drug_labels: [] } },
    { id: 7, data: { id: 'e7', publications: { trusted: [{ id: 'PMID:7', support: null, infores: 'infores:semmeddb' }] }, drug_labels: [] } },
    { id: 8, data: { id: 'e8', publications: {}, drug_labels: [] } }
  ], 'every row in every batch must end up converted');
}

async function test_verify_fails_on_an_unconverted_row_in_a_later_batch() {
  const { pool } = make_fixture([
    { id: 1, data: { id: 'e1', publications: {}, drug_labels: [] } },
    { id: 2, data: { id: 'e2', publications: {}, drug_labels: [] } },
    { id: 3, data: { id: 'e3', publications: { trusted: [
      { id: 'dailymed:a', support: null, infores: 'infores:multiomics-drugapprovals' }
    ] }, drug_labels: [] } }
  ]);
  const verified = await new Migration_1796686788078(pool, 2).verify();

  ast.strictEqual(verified, false, 'a drug label left among the publications of a later batch must fail verification');
}

async function test_verify_passes_on_a_converted_table() {
  const { pool, calls } = make_fixture([
    { id: 1, data: { id: 'e1', publications: {}, drug_labels: [] } },
    { id: 2, data: { id: 'e2', publications: {}, drug_labels: [{ id: 'dailymed:a', infores: 'infores:multiomics-drugapprovals' }] } },
    { id: 3, data: { id: 'e3', publications: { trusted: [{ id: 'PMID:3', support: null, infores: 'infores:semmeddb' }] }, drug_labels: [] } }
  ]);
  const verified = await new Migration_1796686788078(pool, 2).verify();

  ast.strictEqual(verified, true, 'a table with nothing left to convert must pass verification');
  ast.deepStrictEqual(calls.read_params, [[0, 2], [2, 2], [3, 2]], 'verification must read every batch');
  ast.deepStrictEqual(calls.updated_ids, [], 'verification must not write');
}
