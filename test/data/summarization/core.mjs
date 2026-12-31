export { suite }

import * as test from "#test/lib/common.mjs";
import * as bl from "#lib/biolink-model.mjs";
import * as trapi from "#lib/trapi/core.mjs";
import { SummaryPath } from "#lib/summarization/SummaryPath.mjs";
import { SummaryErrors } from "#lib/summarization/SummaryErrors.mjs";
import { biolink_config, sourced_kgraph } from "#test/data/summarization/kgraphs.mjs";

await bl.load_biolink(biolink_config());
trapi.load_trapi({ "query_subject_key": "sn", "query_object_key": "on", "query_version": "2.0" });

const suite = {
  tests: {
    answers_to_summary: _test_answers_to_summary(),
    _merge_fragments: _test_merge_fragments()
  }
};

function _project_errors({actual}) {
  return { "errors": actual.errors };
}

function _test_answers_to_summary() {
  return test.make_function_test({
    "debug-summarization-reports-dropped-analysis": {
      "args": [
        "q1",
        [
          {
            "message": {
              "query_graph": {
                "nodes": {
                  "sn": { "categories": ["biolink:ChemicalEntity"] },
                  "on": { "categories": ["biolink:Disease"], "ids": ["MONDO:0008029"] }
                },
                "edges": {
                  "t_edge": {
                    "subject": "sn",
                    "object": "on",
                    "predicates": ["biolink:treats"],
                    "knowledge_type": "inferred"
                  }
                }
              },
              "knowledge_graph": sourced_kgraph(),
              "auxiliary_graphs": {},
              "results": [
                {
                  "node_bindings": { "sn": { "ids": ["nb1"] }, "on": { "ids": ["nb2"] } },
                  "analyses": [
                    { "resource_id": "infores:arax", "edge_bindings": { "ab1": { "ids": ["eb1"] } } },
                    { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb-missing"] } } }
                  ],
                  "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
                  "normalized_score": 0.7
                }
              ]
            }
          }
        ],
        { "max_hops": 1, "replace_indirect_edges": false, "debug_summarization": true }
      ],
      "expected": {
        "errors": [
          {
            "dropped": "analysis",
            "reason": "edge_not_in_knowledge_graph",
            "agent": "infores:aragorn",
            "count": 1,
            "items": [{ "result_index": 0, "analysis_index": 1, "result_node": "nb1", "edge": "eb-missing" }]
          }
        ]
      },
      "post": _project_errors
    },
    "debug-summarization-reports-failed-property-rule": {
      "args": [
        "q1",
        [
          {
            "message": {
              "query_graph": {
                "nodes": {
                  "sn": { "categories": ["biolink:ChemicalEntity"] },
                  "on": { "categories": ["biolink:Disease"], "ids": ["MONDO:0008029"] }
                },
                "edges": {
                  "t_edge": {
                    "subject": "sn",
                    "object": "on",
                    "predicates": ["biolink:treats"],
                    "knowledge_type": "inferred"
                  }
                }
              },
              "knowledge_graph": {
                "nodes": {
                  "nb1": { "name": "node 1" },
                  "nb2": { "name": "node 2", "categories": ["biolink:Disease"] }
                },
                "edges": {
                  "eb1": {
                    "subject": "nb1",
                    "predicate": "biolink:treats",
                    "object": "nb2",
                    "sources": [
                      {
                        "resource_id": "infores:gtopdb",
                        "resource_role": "primary_knowledge_source"
                      }
                    ],
                    "knowledge_level": "knowledge_assertion"
                  }
                }
              },
              "auxiliary_graphs": {},
              "results": [
                {
                  "node_bindings": { "sn": { "ids": ["nb1"] }, "on": { "ids": ["nb2"] } },
                  "analyses": [
                    { "resource_id": "infores:arax", "edge_bindings": { "ab1": { "ids": ["eb1"] } } }
                  ],
                  "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
                  "normalized_score": 0.7
                }
              ]
            }
          }
        ],
        { "max_hops": 1, "replace_indirect_edges": false, "debug_summarization": true }
      ],
      "expected": {
        "errors": [
          {
            "dropped": "property",
            "reason": "property_rule_failed",
            "agent": "infores:arax",
            "count": 1,
            "items": [
              {
                "node": "nb1",
                "key": "categories",
                "message": "Key: 'categories' not found in object '{\"name\":\"node 1\"}' and no default provided"
              }
            ]
          }
        ]
      },
      "post": _project_errors
    },
    "without-debug-summarization-errors-are-empty": {
      "args": [
        "q1",
        [
          {
            "message": {
              "query_graph": {
                "nodes": {
                  "sn": { "categories": ["biolink:ChemicalEntity"] },
                  "on": { "categories": ["biolink:Disease"], "ids": ["MONDO:0008029"] }
                },
                "edges": {
                  "t_edge": {
                    "subject": "sn",
                    "object": "on",
                    "predicates": ["biolink:treats"],
                    "knowledge_type": "inferred"
                  }
                }
              },
              "knowledge_graph": sourced_kgraph(),
              "auxiliary_graphs": {},
              "results": [
                {
                  "node_bindings": { "sn": { "ids": ["nb1"] }, "on": { "ids": ["nb2"] } },
                  "analyses": [
                    { "resource_id": "infores:arax", "edge_bindings": { "ab1": { "ids": ["eb1"] } } },
                    { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb-missing"] } } }
                  ],
                  "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
                  "normalized_score": 0.7
                }
              ]
            }
          }
        ],
        { "max_hops": 1, "replace_indirect_edges": false }
      ],
      "expected": { "errors": [] },
      "post": _project_errors
    }
  });
}

function _test_merge_fragments() {
  return test.make_function_test({
    "merges-two-agents-into-one-summary": {
      "args": [
        [
          {
            "agents": ["infores:ara1"],
            "paths": [new SummaryPath(["nb1", "e1", "nb2"])],
            "nodes": [
              {
                "id": "nb1",
                "transforms": [(node) => { node.names.push("drug"); node.types.push("biolink:ChemicalEntity"); return null; }]
              },
              {
                "id": "nb2",
                "transforms": [(node) => { node.names.push("disease"); node.types.push("biolink:Disease"); return null; }]
              }
            ],
            "edges": {
              "base": {
                "e1": {
                  "id": "e1",
                  "aras": [],
                  "is_root": true,
                  "knowledge_level": null,
                  "description": null,
                  "subject": null,
                  "object": null,
                  "predicate": null,
                  "predicate_url": null,
                  "predicate_rank": null,
                  "provenance": [],
                  "publications": {},
                  "metadata": { "edge_bindings": ["eb1"], "inverted_id": null, "is_root": true },
                  "trials": [],
                  "drug_labels": []
                }
              },
              "updates": [
                { "id": "e1", "transforms": [(edge) => { edge.predicate = "biolink:treats"; return null; }] }
              ]
            },
            "scores": { "nb1": [{ "normalized_score": 0.5 }] },
            "errors": []
          },
          {
            "agents": ["infores:ara2"],
            "paths": [
              new SummaryPath(["nb1", "e1", "nb2"]),
              new SummaryPath(["nb1", "e2", "nb3", "e1", "nb2"])
            ],
            "nodes": [
              {
                "id": "nb1",
                "transforms": [
                  (node) => { node.types.push("biolink:SmallMolecule"); return null; },
                  (node) => { node.synonyms.push("aspirin"); return null; }
                ]
              }
            ],
            "edges": {
              "base": {
                "e1": {
                  "id": "e1",
                  "aras": [],
                  "is_root": true,
                  "knowledge_level": null,
                  "description": null,
                  "subject": null,
                  "object": null,
                  "predicate": null,
                  "predicate_url": null,
                  "predicate_rank": null,
                  "provenance": [],
                  "publications": {},
                  "metadata": { "edge_bindings": ["eb2"], "inverted_id": null, "is_root": true },
                  "trials": [],
                  "drug_labels": []
                }
              },
              "updates": [
                { "id": "e1", "transforms": [(edge) => { edge.provenance.push({ "infores": "infores:kp1", "records": [] }); return null; }] }
              ]
            },
            "scores": { "nb1": [{ "normalized_score": 0.7 }] },
            "errors": [
              {
                "dropped": "analysis",
                "reason": "edge_not_in_knowledge_graph",
                "agent": "infores:ara2",
                "item": { "result_node": "nb1", "edge": "eb7" }
              },
              {
                "dropped": "analysis",
                "reason": "edge_not_in_knowledge_graph",
                "agent": "infores:ara2",
                "item": { "result_node": "nb1", "edge": "eb7" }
              },
              {
                "dropped": "analysis",
                "reason": "aux_graph_not_in_message",
                "agent": "infores:ara2",
                "item": { "result_node": "nb1", "aux_graph": "ax4" }
              }
            ]
          },
          {
            "agents": ["infores:ara3"],
            "paths": [],
            "nodes": [],
            "edges": { "base": {}, "updates": [] },
            "scores": {},
            "errors": [
              {
                "dropped": "analysis",
                "reason": "edge_not_in_knowledge_graph",
                "agent": "infores:ara3",
                "item": { "result_node": "nb5", "edge": "eb9" }
              }
            ]
          }
        ],
        1,
        new SummaryErrors(true)
      ],
      "post": ({ actual: { error_collector, ...merged } }) => ({ ...merged, "errors": error_collector.to_obj() }),
      "expected": {
        "results": [
          { "paths": ["1cf60ec6", "0ac80c4a"] }
        ],
        "paths": {
          "1cf60ec6": {
            "id": "1cf60ec6",
            "score": 0,
            "subgraph": ["nb1", "e1", "nb2"],
            "aras": ["infores:ara1", "infores:ara2"]
          },
          "0ac80c4a": {
            "id": "0ac80c4a",
            "score": 0,
            "subgraph": ["nb1", "e2", "nb3", "e1", "nb2"],
            "aras": ["infores:ara2"]
          }
        },
        "nodes": {
          "nb1": {
            "id": "nb1",
            "aras": ["infores:ara1", "infores:ara2", "infores:ara2"],
            "descriptions": [],
            "names": ["drug"],
            "types": ["biolink:SmallMolecule", "biolink:ChemicalEntity"],
            "synonyms": ["aspirin"],
            "curies": [],
            "provenance": [],
            "source_time": null
          },
          "nb2": {
            "id": "nb2",
            "aras": ["infores:ara1"],
            "descriptions": [],
            "names": ["disease"],
            "types": ["biolink:Disease"],
            "synonyms": [],
            "curies": [],
            "provenance": [],
            "source_time": null
          }
        },
        "edges": {
          "e1": {
            "id": "e1",
            "aras": ["infores:ara1", "infores:ara2"],
            "is_root": true,
            "knowledge_level": null,
            "description": null,
            "subject": null,
            "object": null,
            "predicate": "biolink:treats",
            "predicate_url": null,
            "predicate_rank": null,
            "provenance": [{ "infores": "infores:kp1", "records": [] }],
            "publications": {},
            "metadata": { "edge_bindings": ["eb1", "eb2"], "inverted_id": null, "is_root": true },
            "trials": [],
            "drug_labels": [],
            "source_time": null
          }
        },
        "scores": { "nb1": [{ "normalized_score": 0.5 }, { "normalized_score": 0.7 }] },
        "errors": [
          {
            "dropped": "analysis",
            "reason": "edge_not_in_knowledge_graph",
            "agent": "infores:ara2",
            "count": 2,
            "items": [{ "result_node": "nb1", "edge": "eb7" }]
          },
          {
            "dropped": "analysis",
            "reason": "aux_graph_not_in_message",
            "agent": "infores:ara2",
            "count": 1,
            "items": [{ "result_node": "nb1", "aux_graph": "ax4" }]
          },
          {
            "dropped": "analysis",
            "reason": "edge_not_in_knowledge_graph",
            "agent": "infores:ara3",
            "count": 1,
            "items": [{ "result_node": "nb5", "edge": "eb9" }]
          }
        ]
      }
    },
    "records-failed-property-rules-under-the-rule-agent": {
      "args": [
        [
          {
            "agents": ["infores:ara1", "infores:ara2"],
            "paths": [],
            "nodes": [
              {
                "id": "nb1",
                "transforms": [
                  (node) => { node.names.push("drug"); return null; },
                  (node) => ({ "key": "categories", "message": "no categories", "context": { "agent": "infores:ara2", "source": { "node": "nb1" } } })
                ]
              }
            ],
            "edges": {
              "base": {},
              "updates": [
                {
                  "id": "e1",
                  "transforms": [
                    (edge) => ({ "key": ["biolink:publications"], "message": "not a list", "context": { "agent": "infores:ara2", "source": { "edge": "eb1" }, "infores": "infores:kp1" } })
                  ]
                }
              ]
            },
            "scores": {},
            "errors": []
          }
        ],
        1,
        new SummaryErrors(true)
      ],
      "post": ({ actual: { error_collector, ...merged } }) => ({ ...merged, "errors": error_collector.to_obj() }),
      "expected": {
        "results": [],
        "paths": {},
        "nodes": {
          "nb1": {
            "id": "nb1",
            "aras": ["infores:ara1", "infores:ara2", "infores:ara1", "infores:ara2"],
            "descriptions": [],
            "names": ["drug"],
            "types": [],
            "synonyms": [],
            "curies": [],
            "provenance": [],
            "source_time": null
          }
        },
        "edges": {
          "e1": {
            "id": "e1",
            "aras": ["infores:ara1", "infores:ara2"],
            "is_root": false,
            "knowledge_level": null,
            "description": null,
            "subject": null,
            "object": null,
            "predicate": null,
            "predicate_url": null,
            "predicate_rank": null,
            "provenance": [],
            "publications": {},
            "metadata": null,
            "trials": [],
            "drug_labels": [],
            "source_time": null
          }
        },
        "scores": {},
        "errors": [
          {
            "dropped": "property",
            "reason": "property_rule_failed",
            "agent": "infores:ara2",
            "count": 2,
            "items": [
              { "node": "nb1", "key": "categories", "message": "no categories" },
              { "edge": "eb1", "key": ["biolink:publications"], "message": "not a list" }
            ]
          }
        ]
      }
    },
    "pathfinder-groups-results-by-sorted-metapath": {
      "args": [
        [
          {
            "agents": ["infores:ara1"],
            "paths": [
              new SummaryPath(["nb1", "e1", "nb2"]),
              new SummaryPath(["nb3", "e2", "nb2"])
            ],
            "nodes": [
              {
                "id": "nb1",
                "transforms": [(node) => { node.types.push("biolink:ChemicalEntity", "biolink:SmallMolecule"); return null; }]
              },
              {
                "id": "nb2",
                "transforms": [(node) => { node.types.push("biolink:Disease"); return null; }]
              },
              {
                "id": "nb3",
                "transforms": [(node) => { node.types.push("biolink:SmallMolecule"); return null; }]
              }
            ],
            "edges": { "base": {}, "updates": [] },
            "scores": {},
            "errors": []
          }
        ],
        3,
        new SummaryErrors(true)
      ],
      "post": ({ actual: { error_collector, ...merged } }) => ({ ...merged, "errors": error_collector.to_obj() }),
      "expected": {
        "results": [
          { "paths": ["1cf60ec6", "382e3f90"] }
        ],
        "paths": {
          "1cf60ec6": {
            "id": "1cf60ec6",
            "score": 0,
            "subgraph": ["nb1", "e1", "nb2"],
            "aras": ["infores:ara1"]
          },
          "382e3f90": {
            "id": "382e3f90",
            "score": 0,
            "subgraph": ["nb3", "e2", "nb2"],
            "aras": ["infores:ara1"]
          }
        },
        "nodes": {
          "nb1": {
            "id": "nb1",
            "aras": ["infores:ara1"],
            "descriptions": [],
            "names": [],
            "types": ["biolink:SmallMolecule", "biolink:ChemicalEntity"],
            "synonyms": [],
            "curies": [],
            "provenance": [],
            "source_time": null
          },
          "nb2": {
            "id": "nb2",
            "aras": ["infores:ara1"],
            "descriptions": [],
            "names": [],
            "types": ["biolink:Disease"],
            "synonyms": [],
            "curies": [],
            "provenance": [],
            "source_time": null
          },
          "nb3": {
            "id": "nb3",
            "aras": ["infores:ara1"],
            "descriptions": [],
            "names": [],
            "types": ["biolink:SmallMolecule"],
            "synonyms": [],
            "curies": [],
            "provenance": [],
            "source_time": null
          }
        },
        "edges": {},
        "scores": {},
        "errors": []
      }
    }
  });
}