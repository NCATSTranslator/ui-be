'use strict';

import { isDeepStrictEqual } from 'node:util';

import * as cmn from '../../lib/common.mjs';
import * as ev from '../../lib/evidence.mjs';
import { pgExec } from '../../lib/postgres_preamble.mjs';

import { BaseMigration } from './BaseMigration.mjs';

export { Migration_1796686788078, _move_drug_labels };

class Migration_1796686788078 extends BaseMigration {

  static identifier = '1796686788078';

  constructor(dbPool, batch_size = 1000) {
    super(dbPool);
    this.batch_size = batch_size;
  }

  async execute(obj=null) {
    await pgExec(this.dbPool, 'LOCK TABLE edge IN SHARE ROW EXCLUSIVE MODE');
    for await (const rows of this._edge_batches()) {
      const changed = [];
      for (const row of rows) {
        const data = _move_drug_labels(row.data);
        if (!isDeepStrictEqual(data, row.data)) {
          changed.push({ id: row.id, data: JSON.stringify(data) });
        }
      }
      if (changed.length > 0) {
        await pgExec(this.dbPool, `
          UPDATE edge SET data = updated.data::jsonb
          FROM unnest($1::bigint[], $2::text[]) AS updated(id, data)
          WHERE edge.id = updated.id`,
          [changed.map((row) => row.id), changed.map((row) => row.data)]);
      }
    }
    return true;
  }

  async verify(obj=null) {
    for await (const rows of this._edge_batches()) {
      if (!rows.every((row) => isDeepStrictEqual(_move_drug_labels(row.data), row.data))) {
        return false;
      }
    }
    return true;
  }

  success_message(obj=null) {
    return `move_drug_labels_out_of_edge_publications`;
  }

  async *_edge_batches() {
    let last_id = 0;
    while (true) {
      const res = await pgExec(this.dbPool,
        'SELECT id, data FROM edge WHERE id > $1 ORDER BY id LIMIT $2', [last_id, this.batch_size]);
      if (res.rows.length === 0) return;
      yield res.rows;
      last_id = res.rows[res.rows.length - 1].id;
    }
  }

}

function _move_drug_labels(data) {
  const publications = {};
  const drug_labels = [...(data.drug_labels ?? [])];
  for (const [knowledge_level, group] of Object.entries(data.publications)) {
    const kept = [];
    for (const publication of group) {
      if (ev.is_drug_label(publication.id, publication.infores)) {
        drug_labels.push({ id: publication.id, infores: publication.infores });
      } else {
        kept.push(publication);
      }
    }
    if (kept.length > 0) {
      publications[knowledge_level] = kept;
    }
  }
  return {
    ...data,
    publications: publications,
    drug_labels: cmn.distinct_array(drug_labels, (label) => `${label.id}|${label.infores}`)
  };
}
