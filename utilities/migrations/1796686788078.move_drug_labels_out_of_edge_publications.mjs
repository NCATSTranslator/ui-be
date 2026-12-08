'use strict';

import * as cmn from '../../lib/common.mjs';
import * as ev from '../../lib/evidence.mjs';

import { BaseMigration } from './BaseMigration.mjs';

export { Migration_1796686788078, _move_drug_labels };

class Migration_1796686788078 extends BaseMigration {

  static identifier = '1796686788078';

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
