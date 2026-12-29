export { suite }

import * as test from "#test/lib/common.mjs";
import * as taglib from "#lib/taglib.mjs";
import * as bl from "#lib/biolink-model.mjs";
import { biolink_config } from "#test/data/summarization/kgraphs.mjs";

await bl.load_biolink(biolink_config());

const suite = {
  tests: {
    make_knode_rules: _test_make_knode_rules(),
    make_kedge_rules: _test_make_kedge_rules(),
    make_rule_group_publications: _test_make_rule_group_publications(),
    make_rule_collect_publication_supporting_text: _test_make_rule_collect_publication_supporting_text(),
    make_rule_collect_clinical_trial_metadata: _test_make_rule_collect_clinical_trial_metadata(),
    make_rule_tag_attribute: _test_make_rule_tag_attribute()
  }
}

function _test_make_knode_rules() {
  return test.make_function_test({
    "extracts-all-node-properties": {
      "args": [],
      "expected": {
        "names": ["node 1"],
        "types": ["biolink:ChemicalEntity"],
        "synonyms": ["syn a", "syn b"],
        "curies": ["CHEBI:1234"],
        "descriptions": ["a description"],
        "annotations": {
          "chemical": {
            "curies": null,
            "approval": null,
            "descriptions": null,
            "indications": null,
            "synonyms": null,
            "roles": null,
            "otc_status": null,
            "clinical_trials": null
          },
          "gene": {
            "curies": null,
            "descriptions": null,
            "name": null,
            "species": null,
            "tdl": null
          },
          "disease": {
            "descriptions": null,
            "curies": null,
            "synonyms": null,
            "clinical_trials": null
          }
        }
      },
      "context": {
        "source": {
          "name": "node 1",
          "categories": ["biolink:ChemicalEntity"],
          "attributes": [
            { "attribute_type_id": "biolink:synonym", "value": ["syn a", "syn b"] },
            { "attribute_type_id": "biolink:equivalent_identifiers", "value": ["CHEBI:1234", "NOTAPREFIX:1"] },
            { "attribute_type_id": "biolink:description", "value": "a description" }
          ]
        },
        "target": {}
      },
      post: test.apply_rules
    },
    "node-without-name": {
      "args": [],
      "expected": [
        {
          "names": [],
          "types": ["biolink:ChemicalEntity"],
          "synonyms": [],
          "curies": [],
          "descriptions": [],
          "annotations": {
            "chemical": {
              "curies": null,
              "approval": null,
              "descriptions": null,
              "indications": null,
              "synonyms": null,
              "roles": null,
              "otc_status": null,
              "clinical_trials": null
            },
            "gene": {
              "curies": null,
              "descriptions": null,
              "name": null,
              "species": null,
              "tdl": null
            },
            "disease": {
              "descriptions": null,
              "curies": null,
              "synonyms": null,
              "clinical_trials": null
            }
          }
        },
        []
      ],
      "context": {
        "source": {
          "categories": ["biolink:ChemicalEntity"],
          "__context__": { "agent": "infores:ara1" }
        },
        "target": {}
      },
      post: test.apply_rules_and_collect_errors
    },
    "node-without-categories": {
      "args": [],
      "expected": [
        {
          "names": ["node 1"],
          "types": [],
          "synonyms": [],
          "curies": [],
          "descriptions": [],
          "annotations": {
            "chemical": {
              "curies": null,
              "approval": null,
              "descriptions": null,
              "indications": null,
              "synonyms": null,
              "roles": null,
              "otc_status": null,
              "clinical_trials": null
            },
            "gene": {
              "curies": null,
              "descriptions": null,
              "name": null,
              "species": null,
              "tdl": null
            },
            "disease": {
              "descriptions": null,
              "curies": null,
              "synonyms": null,
              "clinical_trials": null
            }
          }
        },
        [
          {
            "key": "categories",
            "message": `Key: 'categories' not found in object '{"name":"node 1","__context__":{"agent":"infores:ara1"}}' and no default provided`,
            "context": { "agent": "infores:ara1" }
          }
        ]
      ],
      "context": {
        "source": {
          "name": "node 1",
          "__context__": { "agent": "infores:ara1" }
        },
        "target": {}
      },
      post: test.apply_rules_and_collect_errors
    }
  });
}

function _test_make_kedge_rules() {
  return test.make_function_test({
    "extracts-all-edge-properties": {
      "args": [],
      "expected": {
        "predicate": "treats",
        "provenance": [{ "infores": "infores:gtopdb", "records": [] }],
        "qualifiers": { "object aspect qualifier": "activity or abundance" },
        "subject": "nb1",
        "object": "nb2",
        "publications": {
          "trusted": [{ "id": "PMID:123", "infores": "infores:gtopdb" }]
        },
        "drug_labels": [],
        "supporting_text": {},
        "supporting_trials": {}
      },
      "context": {
        "source": {
          "subject": "nb1",
          "predicate": "biolink:treats",
          "object": "nb2",
          "sources": [
            { "resource_id": "infores:gtopdb", "resource_role": "primary_knowledge_source" }
          ],
          "qualifiers": [
            { "qualifier_type_id": "biolink:object_aspect_qualifier", "qualifier_value": "activity_or_abundance" }
          ],
          "attributes": [
            { "attribute_type_id": "biolink:publications", "value": ["PMID:123"] }
          ],
          "__context__": { "infores": "infores:gtopdb", "knowledge_level": "trusted" }
        },
        "target": {}
      },
      post: test.apply_rules
    }
  });
}

function _test_make_rule_group_publications() {
  return test.make_function_test({
    "single-publication": {
      "args": [],
      "expected": {
        "publications": {
          "test-kl": [
            {"id": "PMID:123", "infores": "test-source"}
          ]
        },
        "drug_labels": []
      },
      "context": {
        "source": {
          "attributes": [
            {"attribute_type_id": "biolink:publications", "value": ["PMID:123"]}
          ],
          "__context__": {"infores":"test-source", "knowledge_level": "test-kl"}
        },
        "target": {}
      },
      post: test.apply_rule
    },
    "multi-publication": {
      "args": [],
      "expected": {
        "publications": {
          "test-kl-1": [
            {"id": "PMID:1", "infores": "test-source-1"},
            {"id": "PMID:2", "infores": "test-source-1"},
            {"id": "PMID:3", "infores": "test-source-2"}
          ],
          "test-kl-2": [
            {"id": "PMID:4", "infores": "test-source-1"},
            {"id": "PMID:1", "infores": "test-source-3"}
          ]
        },
        "drug_labels": []
      },
      "context": {
        "source": [
          {
            "attributes": [
              {"attribute_type_id": "biolink:publications", "value": ["PMID:1", "PMID:2"]}
            ],
            "__context__": {"infores":"test-source-1", "knowledge_level": "test-kl-1"}
          },
          {
            "attributes": [
              {"attribute_type_id": "biolink:publications", "value": ["PMID:4"]}
            ],
            "__context__": {"infores":"test-source-1", "knowledge_level": "test-kl-2"}
          },
          {
            "attributes": [
              {"attribute_type_id": "biolink:publications", "value": ["PMID:3"]}
            ],
            "__context__": {"infores":"test-source-2", "knowledge_level": "test-kl-1"}
          },
          {
            "attributes": [
              {"attribute_type_id": "biolink:publications", "value": ["PMID:1"]}
            ],
            "__context__": {"infores":"test-source-3", "knowledge_level": "test-kl-2"}
          }
        ],
        "target": {}
      },
      post: test.apply_rule
    },
    "duplicate-publication": {
      "args": [],
      "expected": {
        "publications": {
          "test-kl": [
            {"id": "PMID:1", "infores": "test-source"},
            {"id": "PMID:1", "infores": "test-source"}
          ]
        },
        "drug_labels": []
      },
      "context": {
        "source": [
          {
            "attributes": [
              {"attribute_type_id": "biolink:publications", "value": ["PMID:1"]}
            ],
            "__context__": {"infores":"test-source", "knowledge_level": "test-kl"}
          },
          {
            "attributes": [
              {"attribute_type_id": "biolink:publications", "value": ["PMID:1"]}
            ],
            "__context__": {"infores":"test-source", "knowledge_level": "test-kl"}
          }
        ],
        "target": {}
      },
      post: test.apply_rule
    },
    "drug-approvals-dailymed-grouped-as-drug-labels": {
      "args": [],
      "expected": {
        "publications": {
          "trusted": [
            {"id": "PMID:1", "infores": "infores:multiomics-drugapprovals"}
          ]
        },
        "drug_labels": [
          {"id": "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "infores": "infores:multiomics-drugapprovals"},
          {"id": "dailymed:0b3f2a61-7c1d-4e58-9a44-abcdef012345", "infores": "infores:multiomics-drugapprovals"}
        ]
      },
      "context": {
        "source": {
          "attributes": [
            {
              "attribute_type_id": "biolink:publications",
              "value": [
                "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab",
                "PMID:1",
                "dailymed:0b3f2a61-7c1d-4e58-9a44-abcdef012345"
              ]
            }
          ],
          "__context__": {"infores": "infores:multiomics-drugapprovals", "knowledge_level": "trusted"}
        },
        "target": {}
      },
      post: test.apply_rule
    },
    "other-source-dailymed-grouped-as-publication": {
      "args": [],
      "expected": {
        "publications": {
          "trusted": [
            {"id": "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "infores": "infores:dailymed"}
          ]
        },
        "drug_labels": []
      },
      "context": {
        "source": {
          "attributes": [
            {
              "attribute_type_id": "biolink:publications",
              "value": ["dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab"]
            }
          ],
          "__context__": {"infores": "infores:dailymed", "knowledge_level": "trusted"}
        },
        "target": {}
      },
      post: test.apply_rule
    },
    "drug-approvals-dailymed-missing-setid-dropped": {
      "args": [],
      "expected": {
        "publications": {},
        "drug_labels": []
      },
      "context": {
        "source": {
          "attributes": [
            {"attribute_type_id": "biolink:publications", "value": ["dailymed:"]}
          ],
          "__context__": {"infores": "infores:multiomics-drugapprovals", "knowledge_level": "trusted"}
        },
        "target": {}
      },
      post: test.apply_rule
    },
    "no-publications": {
      "args": [],
      "expected": {
        "publications": {},
        "drug_labels": []
      },
      "context": {
        "source": {},
        "target": {}
      },
      post: test.apply_rule
    }
  });
}

function _test_make_rule_collect_publication_supporting_text() {
  const long_text = "The existing publications do not confirm the connection between fatigue syndrome and duration of treatment and type of medications administered (except amantadine in the study of Martinez-Martin et al., as the percentage of patients with fatigue syndrome treated with amantadine was significantly lower).";
  return test.make_function_test({
    "single-sentence": {
      "args": [],
      "expected": {
        "supporting_text": {
          "PMC:4746390": {
            "text": long_text,
            "subject": [269, 278],
            "object": [239, 245]
          }
        }
      },
      "context": {
        "source": {
          "attributes": [
            {
              "attribute_type_id": "biolink:has_supporting_studies",
              "value": {
                "STUDY:1": {
                  "id": "STUDY:1",
                  "category": "biolink:Study",
                  "has_study_results": {
                    "RESULT:1": {
                      "id": "RESULT:1",
                      "xref": ["PMC:4746390"],
                      "supporting_text": [long_text],
                      "subject_location_in_text": [268, 278],
                      "object_location_in_text": [238, 245]
                    }
                  }
                }
              }
            }
          ]
        },
        "target": {}
      },
      post: test.apply_rule
    },
    "multi-sentence": {
      "args": [],
      "expected": {
        "supporting_text": {
          "PMC:4746390": {
            "text": long_text,
            "subject": [269, 278],
            "object": [239, 245]
          },
          "PMC:123": {
            "text": "ok",
            "subject": [1, 1],
            "object": [2, 2]
          }
        }
      },
      "context": {
        "source": {
          "attributes": [
            {
              "attribute_type_id": "biolink:has_supporting_studies",
              "value": {
                "STUDY:1": {
                  "id": "STUDY:1",
                  "category": "biolink:Study",
                  "has_study_results": {
                    "RESULT:1": {
                      "id": "RESULT:1",
                      "xref": ["PMC:4746390"],
                      "supporting_text": [long_text],
                      "subject_location_in_text": [268, 278],
                      "object_location_in_text": [238, 245]
                    },
                    "RESULT:2": {
                      "id": "RESULT:2",
                      "xref": ["PMC:123"],
                      "supporting_text": ["ok"],
                      "subject_location_in_text": [0, 1],
                      "object_location_in_text": [1, 2]
                    }
                  }
                }
              }
            }
          ]
        },
        "target": {}
      },
      post: test.apply_rule
    },
    "non-study-category-skipped": {
      "args": [],
      "expected": {
        "supporting_text": {}
      },
      "context": {
        "source": {
          "attributes": [
            {
              "attribute_type_id": "biolink:has_supporting_studies",
              "value": {
                "CLINICALTRIALS:NCT1": {
                  "id": "CLINICALTRIALS:NCT1",
                  "category": ["biolink:ClinicalTrial"],
                  "has_study_results": {}
                }
              }
            }
          ]
        },
        "target": {}
      },
      post: test.apply_rule
    },
    "no-attributes": {
      "args": [],
      "expected": {
        "supporting_text": {}
      },
      "context": {
        "source": {
          "attributes": []
        },
        "target": {}
      },
      post: test.apply_rule
    }
  });
}

function _test_make_rule_collect_clinical_trial_metadata() {
  return test.make_function_test({
    "single-trial": {
      "args": [],
      "expected": {
        "supporting_trials": {
          "NCT02040909": {
            "phase": 1,
            "status": "TERMINATED",
            "child": true,
            "start_date": "2014-07",
            "size": 91,
            "type": "enrolled",
            "title": "Optimizing Propofol Dosing for (Preterm) Newborn Infants That Need Endotracheal Intubation"
          }
        }
      },
      "context": {
        "source": {
          "attributes": [
            {
              "attribute_type_id": "biolink:has_supporting_studies",
              "value": {
                "CLINICALTRIALS:NCT02040909": {
                  "id": "CLINICALTRIALS:NCT02040909",
                  "category": [
                    "biolink:ClinicalTrial"
                  ],
                  "name": "Optimizing Propofol Dosing for (Preterm) Newborn Infants That Need Endotracheal Intubation",
                  "clinical_trial_phase": "clinical_trial_phase_1",
                  "clinical_trial_primary_purpose": "TREATMENT",
                  "clinical_trial_intervention_model": "SINGLE_GROUP",
                  "clinical_trial_overall_status": "TERMINATED",
                  "clinical_trial_enrollment_type": "ACTUAL",
                  "clinical_trial_start_date": "2014-07",
                  "clinical_trial_enrollment": 91,
                  "clinical_trial_age_stage": [
                    "child"
                  ],
                  "clinical_trial_age_range": "up to 28 days",
                  "clinical_trial_tested_intervention": "yes"
                }
              }
            },
          ]
        },
        "target": {}
      },
      post: test.apply_rule
    }
  });
}

function _test_make_rule_tag_attribute() {
  return test.make_function_test({
    valid_attribute: {
      args: [{
        attr_id: "test-id",
        gen_tag: _gen_test_tag
      }],
      expected: taglib.set_tag(
        _make_empty_taggable_test_obj(),
        _gen_test_tag("1")
      ),
      context: {
        source: {
          attributes: [
            {
              attribute_type_id: "test-id",
              value: "1"
            }
          ]
        },
        target: _make_empty_taggable_test_obj()
      },
      post: test.apply_rule
    },
    no_valid_attribute: {
      args: [{
        attr_id: "test-id",
        gen_tag: _gen_test_tag
      }],
      expected: _make_empty_taggable_test_obj(),
      context: {
        source: {
          attributes: [
            {
              attribute_type_id: "test-id-a",
              value: "1"
            }
          ]
        },
        target: _make_empty_taggable_test_obj()
      },
      post: test.apply_rule
    },
    no_attributes: {
      args: [{
        attr_id: "test-id",
        gen_tag: _gen_test_tag
      }],
      expected: _make_empty_taggable_test_obj(),
      context: {
        source: {},
        target: _make_empty_taggable_test_obj()
      },
      post: test.apply_rule
    }
  });

  function _gen_test_tag(val) {
    return new taglib.Tag({
      id: val,
      name: `Value ${val}`
    });
  }

  function _make_empty_taggable_test_obj() {
    return taglib.make_taggable({});
  }
}

