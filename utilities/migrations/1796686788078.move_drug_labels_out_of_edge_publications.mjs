'use strict';

import { isDeepStrictEqual } from 'node:util';

import * as cmn from '../../lib/common.mjs';
import * as ev from '../../lib/evidence.mjs';
import { pgExec } from '../../lib/postgres_preamble.mjs';

import { BaseMigration } from './BaseMigration.mjs';

export { Migration_1796686788078, _move_drug_labels };

class Migration_1796686788078 extends BaseMigration {

  static identifier = '1796686788078';

  async execute(obj=null) {
    const res = await pgExec(this.dbPool, 'SELECT id, data FROM edge ORDER BY id');
    for (const row of res.rows) {
      const data = _move_drug_labels(row.data);
      if (!isDeepStrictEqual(data, row.data)) {
        await pgExec(this.dbPool, 'UPDATE edge SET data = $1::jsonb WHERE id = $2', [JSON.stringify(data), row.id]);
      }
    }
    return true;
  }

  async verify(obj=null) {
    const res = await pgExec(this.dbPool, 'SELECT data FROM edge');
    return res.rows.every((row) => isDeepStrictEqual(_move_drug_labels(row.data), row.data));
  }

  success_message(obj=null) {
    return `move_drug_labels_out_of_edge_publications`;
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
