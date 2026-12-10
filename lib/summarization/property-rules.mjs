export {
  make_knode_rules,
  make_kedge_rules,
  make_rule_group_publications,
  make_rule_collect_publication_supporting_text,
  make_rule_collect_clinical_trial_metadata,
  make_rule_tag_attribute
}

import {logger} from '../logger.mjs';
import * as cmn from '../common.mjs';
import * as trapi from '../trapi/core.mjs';
import * as trapi_rules from '../trapi/property-rules.mjs';
import * as ev from '../evidence.mjs';
import * as bl from '../biolink-model.mjs';
import * as bta from '../biothings-annotation.mjs';
import * as taglib from '../taglib.mjs';
import * as pred from './predicates.mjs';

function make_knode_rules() {
  return _make_extraction_rules([
    trapi_rules.make_rule_transform_and_aggregate_property({
      source_key: trapi.CONSTANTS.GRAPH.NODE.NAME,
      target_key: 'names',
      transform: (obj, key) => cmn.json_get(obj, key, null)
    }),
    trapi_rules.make_rule_aggregate_property({
      source_key: trapi.CONSTANTS.GRAPH.NODE.CATEGORIES,
      target_key: 'types'
    }),
    trapi_rules.make_rule_transform_attribute_value({
      attr_id: bl.tag_biolink('synonym'),
      transform: cmn.identity,
      update: (target, synonyms) => {
        const current = cmn.json_set_default_and_get(target, "synonyms", []);
        current.push(...synonyms);
        return target;
      },
      default_value: []
    }),
    trapi_rules.make_rule_map_attributes({
      attr_ids: [bl.tag_biolink('equivalent_identifiers')],
      target_key: 'curies',
      transform: attr => {
        const valid_curies = [];
        trapi.get_attr_val(attr).forEach(curie => {
          if (bl.is_valid_curie(curie)) {
            valid_curies.push(curie)
          }
        });
        return valid_curies;
      }
    }),
    trapi_rules.make_rule_collect_attribute_values({
      attr_ids: [bl.tag_biolink('description')],
      target_key: 'descriptions',
    }),
    bta.make_rule_collect_chemical_annotations(),
    bta.make_rule_collect_gene_annotations(),
    bta.make_rule_collect_disease_annotations()
  ]);
}

function make_kedge_rules() {
  return _make_extraction_rules([
    trapi_rules.make_rule_transform_property({
      source_key: trapi.CONSTANTS.GRAPH.EDGE.PREDICATE,
      target_key: 'predicate',
      transform: (obj, key) => bl.sanitize_biolink_item(cmn.json_get(obj, key))
    }),
    trapi_rules.make_rule_transform_and_aggregate_property({
      source_key: trapi.CONSTANTS.GRAPH.SOURCES.KEY,
      target_key: 'provenance',
      transform: (obj, key) => trapi.get_primary_source(obj)
    }),
    trapi_rules.make_rule_transform_property({
      source_key: trapi.CONSTANTS.GRAPH.EDGE.QUALIFIER.KEY,
      target_key: 'qualifiers',
      transform: (obj, key) => pred.get_kedge_qualifiers(obj)
    }),
    trapi_rules.make_rule_get_property({
      source_key: trapi.CONSTANTS.GRAPH.EDGE.SUBJECT,
      target_key: 'subject'
    }),
    trapi_rules.make_rule_get_property({
      source_key: trapi.CONSTANTS.GRAPH.EDGE.OBJECT,
      target_key: 'object'
    }),
    make_rule_group_publications(),
    make_rule_collect_publication_supporting_text(),
    make_rule_collect_clinical_trial_metadata()
  ]);
}

/* A rule for grouping the IDs found in the publications attribute of an edge.
 *
 * Invalid IDs and GO_REFs are dropped. The remaining IDs are placed into one of two groups:
 *   - Drug labels: dailymed IDs that come from the Drug Approvals KP. These are collected as a flat list under
 *     `drug_labels`, as objects holding the ID and the infores of the source that provided it.
 *   - Publications: every other ID. These are collected under `publications`, keyed by the knowledge level of the
 *     edge, as objects holding the ID and the infores of the source that provided it.
 *
 * @returns {function} - The extraction rule.
 */
function make_rule_group_publications() {
  const attr_ids = ['publications'];
  return trapi_rules.make_rule_map_attributes({
    attr_ids: attr_ids.map(bl.tag_biolink),
    transform: (attr, edge_context) => {
      const pids = trapi.get_attr_val(attr);
      const publications = [];
      for (let i = 0; i < pids.length; i++) {
        const pid = pids[i];
        if (!ev.is_valid_id(pid) || ev.is_go_ref(pid)) {
          if (logger.isLevelEnabled("debug")) {
            logger.debug(`Filtering publication: ${pid}`);
          }
          continue;
        }
        publications.push({
          id: ev.sanitize(pid),
          infores: edge_context.infores,
          knowledge_level: edge_context.knowledge_level,
          is_drug_label: ev.is_drug_label(pid, edge_context.infores)
        });
      }
      return publications;
    },
    update: (edge, publications) => {
      const current = cmn.json_set_default_and_get(edge, trapi.CONSTANTS.ATTRIBUTES.ID.PUBLICATIONS, {});
      const drug_labels = cmn.json_set_default_and_get(edge, 'drug_labels', []);
      for (const publication of publications) {
        if (publication.is_drug_label) {
          drug_labels.push({id: publication.id, infores: publication.infores});
          continue;
        }
        const group = cmn.json_set_default_and_get(current, publication.knowledge_level, []);
        group.push({id: publication.id, infores: publication.infores});
      }
      return edge;
    }
  });
}

/* A special rule for extracting supporting text for a publication.
 *
 * @returns {function} - The extraction rule.
 */
function make_rule_collect_publication_supporting_text() {
  return trapi_rules.make_rule_map_attributes({
    attr_ids: [bl.tag_biolink('has_supporting_studies')],
    transform: __process_publication_studies,
    update: _merge_records_list(trapi.CONSTANTS.ATTRIBUTES.ID.SUPPORTING_TEXT)
  });

  function __process_publication_studies(supporting_studies) {
    const studies = Object.values(trapi.get_attr_val(supporting_studies));
    const text_records = {};
    for (let i = 0; i < studies.length; i++) {
      const study = studies[i];
      let category = study.category;
      if (cmn.is_array(category)) {
        category = category[0];
      }
      if (bl.tag_biolink('Study') !== category) continue;
      const results = Object.values(study.has_study_results || {});
      for (let j = 0; j < results.length; j++) {
        const result = results[j];
        const ids = result.xref || [];
        const text = result.supporting_text?.[0] || null;
        if (null === text) {
          logger.warn(`Found no supporting text for result with ID: ${result.id}`);
          continue;
        }
        const subject = __correct_index(result.subject_location_in_text);
        const object = __correct_index(result.object_location_in_text);
        for (let k = 0; k < ids.length; k++) {
          const id = ids[k];
          if (!cmn.is_missing(text_records[id])) {
            logger.warn(`Found multiple text records for ${id} in study result with ID: ${result.id}`);
            continue;
          }
          text_records[id] = { text, subject, object };
        }
      }
    }
    return text_records;
  }

  function __correct_index(range) {
    if (cmn.is_missing(range)) return null;
    return [range[0]+1, range[1]];
  }
}

function make_rule_collect_clinical_trial_metadata() {
  return trapi_rules.make_rule_map_attributes({
    attr_ids: [bl.tag_biolink('has_supporting_studies')],
    transform: __process_clinical_studies,
    update: _merge_records_list(trapi.CONSTANTS.ATTRIBUTES.ID.SUPPORTING_TRIALS)
  });

  function __process_clinical_studies(supporting_studies) {
    const trials = trapi.get_attr_val(supporting_studies);
    const trial_ids = Object.keys(trials);
    const trial_records = {};
    for (let i = 0; i < trial_ids.length; i++) {
      const trial_id = trial_ids[i];
      if (!ev.is_clinical_trial(trial_id)) continue;
      const raw_trial_id = trial_id.split(":")[1];
      const trial = trials[trial_id];
      trial_records[raw_trial_id] = {
        phase: __process_clinical_trial_phase(trial),
        status: trial["clinical_trial_overall_status"],
        child: trial["clinical_trial_age_stage"].includes("child"),
        start_date: trial["clinical_trial_start_date"],
        size: trial["clinical_trial_enrollment"],
        type: trial["clinical_trial_enrollment_type"] === "ACTUAL" ? "enrolled" : "anticipated",
        title: trial["name"]
      }
    }
    return trial_records;
  }

  function __process_clinical_trial_phase(trial) {
    const phase_string = trial["clinical_trial_phase"];
    if (cmn.is_missing(phase_string)) return null;
    if (phase_string.endsWith("1_to_2")) return 1.5;
    return parseInt(phase_string[phase_string.length-1]);
  }
}

function make_rule_tag_attribute({attr_id, gen_tag}) {
  return trapi_rules.make_rule_transform_attribute_value({
    attr_id: attr_id,
    transform: gen_tag,
    update: (obj, tags) => {
      if (cmn.is_missing(tags)) return obj;
      if (!cmn.is_array(tags)) {
        taglib.set_tag(obj, tags);
        return obj;
      }
      for (const tag of tags) {
        taglib.set_tag(obj, tag);
      }
      return obj;
    }
  });
}

function _merge_records_list(target_key) {
  return (obj, records_list) => {
    const current_records = cmn.json_set_default_and_get(obj, target_key, {});
    for (const records of records_list) {
      for (const [record_id, record] of Object.entries(records)) {
        if (!cmn.is_missing(current_records[record_id])) {
          logger.warn(`Unexpectedly found multiple records with the same ID: ${record_id}\n  Existing: ${JSON.stringify(current_records[record_id])}\n  New Record: ${JSON.stringify(record)}`);
        } else {
          current_records[record_id] = records[record_id];
        }
      }
    }
    return obj;
  }
}

function _make_extraction_rules(rules) {
  return (src, cxt) => {
    return rules.map(rule => { return rule(src, cxt); });
  };
}
