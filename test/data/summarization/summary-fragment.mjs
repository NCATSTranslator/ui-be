export { suite }

import * as test from "#test/lib/common.mjs";
import * as bl from "#lib/biolink-model.mjs";
import * as trapi from "#lib/trapi/core.mjs";
import * as id from "#lib/summarization/identifiers.mjs";
import { SummaryEdge } from "#lib/summarization/SummaryEdge.mjs";
import { SummaryPath } from "#lib/summarization/SummaryPath.mjs";
import {
  biolink_config,
  simple_kgraph,
  sourced_kgraph,
  dangling_object_kgraph,
  with_support_kgraph,
  dead_support_kgraph
} from "#test/data/summarization/kgraphs.mjs";
import {
  SummaryFragment,
  SummaryFragmentEdges,
  MissingInforesError,
  InvalidEdgeSourcesError,
  NodeBindingNotFoundError
} from "#lib/summarization/summary-fragment.mjs";

await bl.load_biolink(biolink_config());
trapi.load_trapi({ "query_subject_key": "sn", "query_object_key": "on", "query_version": "2.0" });

const suite = {
  tests: {
    answers_to_summary_fragments: _test_answers_to_summary_fragments(),
    answer_to_fragments: _test_answer_to_fragments(),
    result_to_fragment: _test_result_to_fragment(),
    analysis_to_fragment: _test_analysis_to_fragment(),
    gen_kedge_transforms: _test_gen_kedge_transforms(),
    make_error_fragment: _test_make_error_fragment(),
    SummaryFragment: _test_SummaryFragment(),
    SummaryFragmentEdges: _test_SummaryFragmentEdges(),
    _make_fragment_config: _test_make_fragment_config(),
    _get_result_endpoints: _test_get_result_endpoints(),
    _flatten_binding: _test_flatten_binding(),
    _get_result_scoring_components: _test_get_result_scoring_components(),
    _make_knode_transform: _test_make_knode_transform(),
    _make_kedge_transform: _test_make_kedge_transform(),
    _get_knowledge_level: _test_get_knowledge_level()
  },
  skip: {
    gen_knode_transforms: true,
    MissingInforesError: true,
    InvalidEdgeSourcesError: true,
    NodeBindingNotFoundError: true
  }
};

function _name_and_agent_rules(knode, context) {
  return [knode.name, context.agent];
}

function _predicate_and_context_rules(kedge, context) {
  return [kedge.predicate, context.agent, context.infores, context.knowledge_level];
}

function _source_rules(kelement, context) {
  return [context.source];
}

function _throwing_kedge_rules(kedge, context) {
  throw Object.assign(new RangeError("rule exploded"), {
    "stack": "RangeError: rule exploded\n"
      + "    at some_rule (file:///srv/lib/summarization/property-rules.mjs:42:7)"
  });
}

function _error_recording_knode_rules(knode, context) {
  const agent_errors = context.errors[context.agent] ?? (context.errors[context.agent] = []);
  agent_errors.push(knode.name);
  return [];
}

function _make_summary_edge(eid, edge_binding, is_root, inverted_id = null) {
  const summary_edge = new SummaryEdge(eid);
  summary_edge.is_root = is_root;
  summary_edge.metadata = {
    edge_bindings: [edge_binding],
    inverted_id: inverted_id,
    is_root: is_root
  };
  return summary_edge;
}

function _merged_summary_edge(eid, edge_bindings, is_root, metadata_is_root = is_root) {
  const summary_edge = _make_summary_edge(eid, edge_bindings[0], metadata_is_root);
  summary_edge.is_root = is_root;
  summary_edge.metadata.edge_bindings = edge_bindings;
  return summary_edge;
}

function _test_answers_to_summary_fragments() {
  const eid = id.gen_eid("eb1", sourced_kgraph(), false, true);
  return test.make_function_test({
    "rules-share-the-errors-accumulator": {
      "args": [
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
                    { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } }
                  ],
                  "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
                  "normalized_score": 0.7
                }
              ]
            }
          },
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
                    { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } }
                  ],
                  "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
                  "normalized_score": 0.7
                }
              ]
            }
          }
        ],
        _error_recording_knode_rules,
        _predicate_and_context_rules,
        { "max_hops": 1, "replace_indirect_edges": false }
      ],
      "expected": [
        [
          {
            "agents": ["infores:aragorn"],
            "paths": [new SummaryPath(["nb1", eid, "nb2"])],
            "nodes": [
              { "id": "nb1", "transforms": [] },
              { "id": "nb2", "transforms": [] }
            ],
            "edges": {
              "base": { [eid]: _make_summary_edge(eid, "eb1", true) },
              "updates": [{ "id": eid, "transforms": ["biolink:treats", "infores:aragorn", "infores:gtopdb", "trusted"] }]
            },
            "scores": { "nb1": [{ "confidence": 1, "novelty": 0.5, "clinical_evidence": 0, "normalized_score": 0.7 }] },
            "errors": []
          },
          {
            "agents": ["infores:aragorn"],
            "paths": [new SummaryPath(["nb1", eid, "nb2"])],
            "nodes": [
              { "id": "nb1", "transforms": [] },
              { "id": "nb2", "transforms": [] }
            ],
            "edges": {
              "base": { [eid]: _make_summary_edge(eid, "eb1", true) },
              "updates": [{ "id": eid, "transforms": ["biolink:treats", "infores:aragorn", "infores:gtopdb", "trusted"] }]
            },
            "scores": { "nb1": [{ "confidence": 1, "novelty": 0.5, "clinical_evidence": 0, "normalized_score": 0.7 }] },
            "errors": []
          }
        ],
        { "infores:aragorn": ["node 1", "node 2", "node 1", "node 2"] }
      ]
    },
    "no-answers": {
      "args": [
        [],
        _name_and_agent_rules,
        _predicate_and_context_rules,
        { "max_hops": 1, "replace_indirect_edges": false }
      ],
      "expected": [[], {}]
    }
  });
}

function _test_answer_to_fragments() {
  const eid = id.gen_eid("eb1", sourced_kgraph(), false, true);
  return test.make_function_test({
    "no-results-key": {
      "args": [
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
            "auxiliary_graphs": {}
          }
        },
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {}
      ],
      "expected": []
    },
    "no-data-response": {
      "args": [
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
            "results": []
          }
        },
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {}
      ],
      "expected": []
    },
    "results-without-kgraph": {
      "args": [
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
            "results": [
              {
                "node_bindings": { "sn": { "ids": ["nb1"] }, "on": { "ids": ["nb2"] } },
                "analyses": [
                  { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } }
                ],
                "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
                "normalized_score": 0.7
              }
            ]
          }
        },
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {}
      ],
      "expected": trapi._MissingKnowledgeGraphError
    },
    "error-only-result-is-kept": {
      "args": [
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
                  { "edge_bindings": { "ab1": { "ids": ["eb1"] } } }
                ],
                "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
                "normalized_score": 0.7
              }
            ]
          }
        },
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {}
      ],
      "expected": [
        {
          "agents": [],
          "paths": [],
          "nodes": [],
          "edges": { "base": {}, "updates": [] },
          "scores": {},
          "errors": [
            {
              "dropped": "analysis",
              "reason": "analysis_has_no_resource_id",
              "agent": "unknown",
              "item": { "result_index": 0, "analysis_index": 0, "result_node": "nb1" }
            },
            {
              "dropped": "result",
              "reason": "result_has_no_paths",
              "agent": "unknown",
              "item": { "result_index": 0, "result_node": "nb1" }
            }
          ]
        }
      ]
    },
    "result-index-identifies-the-dropped-result": {
      "args": [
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
                  { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } }
                ],
                "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
                "normalized_score": 0.7
              },
              {
                "node_bindings": { "on": { "ids": ["nb2"] } },
                "analyses": [
                  { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } }
                ],
                "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
                "normalized_score": 0.7
              }
            ]
          }
        },
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {}
      ],
      "expected": [
        {
          "agents": ["infores:aragorn"],
          "paths": [new SummaryPath(["nb1", eid, "nb2"])],
          "nodes": [
            { "id": "nb1", "transforms": ["node 1", "infores:aragorn"] },
            { "id": "nb2", "transforms": ["node 2", "infores:aragorn"] }
          ],
          "edges": {
            "base": { [eid]: _make_summary_edge(eid, "eb1", true) },
            "updates": [{ "id": eid, "transforms": ["biolink:treats", "infores:aragorn", "infores:gtopdb", "trusted"] }]
          },
          "scores": { "nb1": [{ "confidence": 1, "novelty": 0.5, "clinical_evidence": 0, "normalized_score": 0.7 }] },
          "errors": []
        },
        {
          "agents": ["unknown"],
          "paths": [],
          "nodes": [],
          "edges": { "base": {}, "updates": [] },
          "scores": {},
          "errors": [
            {
              "dropped": "result",
              "reason": "node_binding_missing",
              "agent": "unknown",
              "item": { "result_index": 1, "query_node": "sn" }
            }
          ]
        }
      ]
    }
  });
}

function _test_result_to_fragment() {
  const eid = id.gen_eid("eb1", sourced_kgraph(), false, true);
  const pid = id.gen_pid(["nb1", eid, "nb2"]);
  return test.make_function_test({
    "single-analysis-with-score": {
      "args": [
        {
          "node_bindings": { "sn": { "ids": ["nb1"] }, "on": { "ids": ["nb2"] } },
          "analyses": [
            { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } }
          ],
          "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
          "normalized_score": 0.7
        },
        sourced_kgraph(),
        {},
        "sn",
        "on",
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [new SummaryPath(["nb1", eid, "nb2"])],
        "nodes": [
          { "id": "nb1", "transforms": ["node 1", "infores:aragorn"] },
          { "id": "nb2", "transforms": ["node 2", "infores:aragorn"] }
        ],
        "edges": {
          "base": { [eid]: _make_summary_edge(eid, "eb1", true) },
          "updates": [{ "id": eid, "transforms": ["biolink:treats", "infores:aragorn", "infores:gtopdb", "trusted"] }]
        },
        "scores": { "nb1": [{ "confidence": 1, "novelty": 0.5, "clinical_evidence": 0, "normalized_score": 0.7 }] },
        "errors": []
      }
    },
    "multiple-analyses-are-merged": {
      "args": [
        {
          "node_bindings": { "sn": { "ids": ["nb1"] }, "on": { "ids": ["nb2"] } },
          "analyses": [
            { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } },
            { "resource_id": "infores:biothings-explorer", "edge_bindings": { "ab1": { "ids": ["eb1"] } } }
          ],
          "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
          "normalized_score": 0.7
        },
        sourced_kgraph(),
        {},
        "sn",
        "on",
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn", "infores:biothings-explorer"],
        "paths": [new SummaryPath(["nb1", eid, "nb2"]), new SummaryPath(["nb1", eid, "nb2"])],
        "nodes": [
          { "id": "nb1", "transforms": ["node 1", "infores:aragorn"] },
          { "id": "nb2", "transforms": ["node 2", "infores:aragorn"] },
          { "id": "nb1", "transforms": ["node 1", "infores:biothings-explorer"] },
          { "id": "nb2", "transforms": ["node 2", "infores:biothings-explorer"] }
        ],
        "edges": {
          "base": { [eid]: _merged_summary_edge(eid, ["eb1", "eb1"], true) },
          "updates": [
            { "id": eid, "transforms": ["biolink:treats", "infores:aragorn", "infores:gtopdb", "trusted"] },
            { "id": eid, "transforms": ["biolink:treats", "infores:biothings-explorer", "infores:gtopdb", "trusted"] }
          ]
        },
        "scores": { "nb1": [{ "confidence": 1, "novelty": 0.5, "clinical_evidence": 0, "normalized_score": 0.7 }] },
        "errors": []
      }
    },
    "multiple-pathfinder-analyses-are-merged": {
      "args": [
        {
          "node_bindings": { "sn": { "ids": ["nb1"] }, "on": { "ids": ["nb2"] } },
          "analyses": [
            { "resource_id": "infores:aragorn", "path_bindings": { "pb1": { "ids": ["ax1"] } }, "score": 0.9 },
            { "resource_id": "infores:biothings-explorer", "path_bindings": { "pb1": { "ids": ["ax2"] } }, "score": 0.4 }
          ],
          "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
          "normalized_score": 0.7
        },
        sourced_kgraph(),
        {
          "ax1": { "edges": ["eb1"] },
          "ax2": { "edges": ["eb2"] }
        },
        "sn",
        "on",
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn", "infores:biothings-explorer"],
        "paths": [
          { "id": pid, "score": 0.9, "subgraph": ["nb1", eid, "nb2"], "aras": [] },
          { "id": pid, "score": 0.4, "subgraph": ["nb1", eid, "nb2"], "aras": [] }
        ],
        "nodes": [
          { "id": "nb1", "transforms": ["node 1", "infores:aragorn"] },
          { "id": "nb2", "transforms": ["node 2", "infores:aragorn"] },
          { "id": "nb1", "transforms": ["node 1", "infores:biothings-explorer"] },
          { "id": "nb2", "transforms": ["node 2", "infores:biothings-explorer"] }
        ],
        "edges": {
          "base": { [eid]: _merged_summary_edge(eid, ["eb1", "eb2"], true) },
          "updates": [
            { "id": eid, "transforms": ["biolink:treats", "infores:aragorn", "infores:gtopdb", "trusted"] },
            { "id": eid, "transforms": ["biolink:treats", "infores:biothings-explorer", "infores:arax", "inferred"] }
          ]
        },
        "scores": { "nb1": [{ "confidence": 1, "novelty": 0.5, "clinical_evidence": 0, "normalized_score": 0.7 }] },
        "errors": []
      }
    },
    "error-analysis-gets-no-score": {
      "args": [
        {
          "node_bindings": { "sn": { "ids": ["nb1"] }, "on": { "ids": ["nb2"] } },
          "analyses": [
            { "edge_bindings": { "ab1": { "ids": ["eb1"] } } }
          ],
          "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
          "normalized_score": 0.7
        },
        sourced_kgraph(),
        {},
        "sn",
        "on",
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": [],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "analysis",
            "reason": "analysis_has_no_resource_id",
            "agent": "unknown",
            "item": { "analysis_index": 0, "result_node": "nb1" }
          },
          {
            "dropped": "result",
            "reason": "result_has_no_paths",
            "agent": "unknown",
            "item": { "result_node": "nb1" }
          }
        ]
      }
    },
    "dropped-analysis-is-identified-by-index": {
      "args": [
        {
          "node_bindings": { "sn": { "ids": ["nb1"] }, "on": { "ids": ["nb2"] } },
          "analyses": [
            { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } },
            { "resource_id": "infores:biothings-explorer", "edge_bindings": { "ab1": { "ids": ["eb-missing"] } } }
          ],
          "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
          "normalized_score": 0.7
        },
        sourced_kgraph(),
        {},
        "sn",
        "on",
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn", "infores:biothings-explorer"],
        "paths": [new SummaryPath(["nb1", eid, "nb2"])],
        "nodes": [
          { "id": "nb1", "transforms": ["node 1", "infores:aragorn"] },
          { "id": "nb2", "transforms": ["node 2", "infores:aragorn"] }
        ],
        "edges": {
          "base": { [eid]: _make_summary_edge(eid, "eb1", true) },
          "updates": [{ "id": eid, "transforms": ["biolink:treats", "infores:aragorn", "infores:gtopdb", "trusted"] }]
        },
        "scores": { "nb1": [{ "confidence": 1, "novelty": 0.5, "clinical_evidence": 0, "normalized_score": 0.7 }] },
        "errors": [
          {
            "dropped": "analysis",
            "reason": "edge_not_in_knowledge_graph",
            "agent": "infores:biothings-explorer",
            "item": { "analysis_index": 1, "result_node": "nb1", "edge": "eb-missing" }
          }
        ]
      }
    },
    "analysis-with-no-resource-id-is-not-credited": {
      "args": [
        {
          "node_bindings": { "sn": { "ids": ["nb1"] }, "on": { "ids": ["nb2"] } },
          "analyses": [
            { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } },
            { "edge_bindings": { "ab1": { "ids": ["eb1"] } } }
          ],
          "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
          "normalized_score": 0.7
        },
        sourced_kgraph(),
        {},
        "sn",
        "on",
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [new SummaryPath(["nb1", eid, "nb2"])],
        "nodes": [
          { "id": "nb1", "transforms": ["node 1", "infores:aragorn"] },
          { "id": "nb2", "transforms": ["node 2", "infores:aragorn"] }
        ],
        "edges": {
          "base": { [eid]: _make_summary_edge(eid, "eb1", true) },
          "updates": [{ "id": eid, "transforms": ["biolink:treats", "infores:aragorn", "infores:gtopdb", "trusted"] }]
        },
        "scores": { "nb1": [{ "confidence": 1, "novelty": 0.5, "clinical_evidence": 0, "normalized_score": 0.7 }] },
        "errors": [
          {
            "dropped": "analysis",
            "reason": "analysis_has_no_resource_id",
            "agent": "unknown",
            "item": { "analysis_index": 1, "result_node": "nb1" }
          }
        ]
      }
    },
    "analysis-from-unknown-agent-is-not-credited": {
      "args": [
        {
          "node_bindings": { "sn": { "ids": ["nb1"] }, "on": { "ids": ["nb2"] } },
          "analyses": [
            { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } },
            { "resource_id": "infores:not-a-real-ara", "edge_bindings": { "ab1": { "ids": ["eb1"] } } }
          ],
          "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
          "normalized_score": 0.7
        },
        sourced_kgraph(),
        {},
        "sn",
        "on",
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [new SummaryPath(["nb1", eid, "nb2"])],
        "nodes": [
          { "id": "nb1", "transforms": ["node 1", "infores:aragorn"] },
          { "id": "nb2", "transforms": ["node 2", "infores:aragorn"] }
        ],
        "edges": {
          "base": { [eid]: _make_summary_edge(eid, "eb1", true) },
          "updates": [{ "id": eid, "transforms": ["biolink:treats", "infores:aragorn", "infores:gtopdb", "trusted"] }]
        },
        "scores": { "nb1": [{ "confidence": 1, "novelty": 0.5, "clinical_evidence": 0, "normalized_score": 0.7 }] },
        "errors": [
          {
            "dropped": "analysis",
            "reason": "analysis_has_unknown_resource_id",
            "agent": "infores:not-a-real-ara",
            "item": { "analysis_index": 1, "result_node": "nb1" }
          }
        ]
      }
    },
    "missing-start-binding": {
      "args": [
        {
          "node_bindings": { "on": { "ids": ["nb2"] } },
          "analyses": [
            { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } }
          ],
          "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
          "normalized_score": 0.7
        },
        sourced_kgraph(),
        {},
        "sn",
        "on",
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["unknown"],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "result",
            "reason": "node_binding_missing",
            "agent": "unknown",
            "item": { "query_node": "sn" }
          }
        ]
      }
    },
    "path-less-result-is-recorded": {
      "args": [
        {
          "node_bindings": { "sn": { "ids": ["nb1"] }, "on": { "ids": ["nb2"] } },
          "analyses": [
            { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb2"] } } }
          ],
          "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
          "normalized_score": 0.7
        },
        with_support_kgraph(),
        {},
        "sn",
        "on",
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [],
        "nodes": [
          { "id": "nb1", "transforms": ["node 1", "infores:aragorn"] },
          { "id": "nb2.1", "transforms": ["node 2.1", "infores:aragorn"] }
        ],
        "edges": { "base": {}, "updates": [] },
        "scores": { "nb1": [{ "confidence": 1, "novelty": 0.5, "clinical_evidence": 0, "normalized_score": 0.7 }] },
        "errors": [
          {
            "dropped": "analysis",
            "reason": "analysis_produced_no_paths",
            "agent": "infores:aragorn",
            "item": { "analysis_index": 0, "result_node": "nb1" }
          },
          {
            "dropped": "result",
            "reason": "result_has_no_paths",
            "agent": "unknown",
            "item": { "result_node": "nb1" }
          }
        ]
      }
    },
    "bound-node-not-in-knowledge-graph": {
      "args": [
        {
          "node_bindings": { "sn": { "ids": ["nb-missing"] }, "on": { "ids": ["nb2"] } },
          "analyses": [
            { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } }
          ],
          "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
          "normalized_score": 0.7
        },
        sourced_kgraph(),
        {},
        "sn",
        "on",
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["unknown"],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "result",
            "reason": "bound_node_not_in_knowledge_graph",
            "agent": "unknown",
            "item": { "query_node": "sn", "node": "nb-missing" }
          }
        ]
      }
    },
    "missing-analyses": {
      "args": [
        {
          "node_bindings": { "sn": { "ids": ["nb1"] }, "on": { "ids": ["nb2"] } }
        },
        sourced_kgraph(),
        {},
        "sn",
        "on",
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": [],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "result",
            "reason": "result_has_no_paths",
            "agent": "unknown",
            "item": { "result_node": "nb1" }
          }
        ]
      }
    }
  });
}

function _test_analysis_to_fragment() {
  const eid = id.gen_eid("eb1", sourced_kgraph(), false, true);
  return test.make_function_test({
    "single-edge": {
      "args": [
        { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } },
        sourced_kgraph(),
        {},
        "nb1",
        ["nb2"],
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [new SummaryPath(["nb1", eid, "nb2"])],
        "nodes": [
          { "id": "nb1", "transforms": ["node 1", "infores:aragorn"] },
          { "id": "nb2", "transforms": ["node 2", "infores:aragorn"] }
        ],
        "edges": {
          "base": { [eid]: _make_summary_edge(eid, "eb1", true) },
          "updates": [{ "id": eid, "transforms": ["biolink:treats", "infores:aragorn", "infores:gtopdb", "trusted"] }]
        },
        "scores": {},
        "errors": []
      }
    },
    "missing-resource-id": {
      "args": [
        { "edge_bindings": { "ab1": { "ids": ["eb1"] } } },
        sourced_kgraph(),
        {},
        "nb1",
        ["nb2"],
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": [],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "analysis",
            "reason": "analysis_has_no_resource_id",
            "agent": "unknown",
            "item": { "result_node": "nb1" }
          }
        ]
      }
    },
    "analysis-has-unknown-resource-id": {
      "args": [
        { "resource_id": "infores:not-a-real-ara", "edge_bindings": { "ab1": { "ids": ["eb1"] } } },
        sourced_kgraph(),
        {},
        "nb1",
        ["nb2"],
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": [],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "analysis",
            "reason": "analysis_has_unknown_resource_id",
            "agent": "infores:not-a-real-ara",
            "item": { "result_node": "nb1" }
          }
        ]
      }
    },
    "edge-binding-not-found": {
      "args": [
        { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb-missing"] } } },
        sourced_kgraph(),
        {},
        "nb1",
        ["nb2"],
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "analysis",
            "reason": "edge_not_in_knowledge_graph",
            "agent": "infores:aragorn",
            "item": { "result_node": "nb1", "edge": "eb-missing" }
          }
        ]
      }
    },
    "summary-analysis-construction-failed": {
      "args": [
        { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } },
        dangling_object_kgraph(),
        {},
        "nb1",
        ["nb2"],
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "analysis",
            "reason": "analysis_construction_failed",
            "agent": "infores:aragorn",
            "item": { "result_node": "nb1" }
          }
        ]
      }
    },
    "missing-support-paths": {
      "args": [
        { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } },
        dead_support_kgraph(),
        { "ax1": { "edges": ["eb2"] } },
        "nb1",
        ["nb2"],
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "analysis",
            "reason": "support_graph_produced_no_paths",
            "agent": "infores:aragorn",
            "item": { "result_node": "nb1", "aux_graph": "ax1", "supported_edge": "eb1" }
          }
        ]
      }
    },
    "no-path-from-start-to-end": {
      "args": [
        { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb2"] } } },
        with_support_kgraph(),
        {},
        "nb1",
        ["nb2"],
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [],
        "nodes": [
          { "id": "nb1", "transforms": ["node 1", "infores:aragorn"] },
          { "id": "nb2.1", "transforms": ["node 2.1", "infores:aragorn"] }
        ],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "analysis",
            "reason": "analysis_produced_no_paths",
            "agent": "infores:aragorn",
            "item": { "result_node": "nb1" }
          }
        ]
      }
    },
    "aux-graph-not-in-message": {
      "args": [
        { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } },
        dead_support_kgraph(),
        {},
        "nb1",
        ["nb2"],
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "analysis",
            "reason": "aux_graph_not_in_message",
            "agent": "infores:aragorn",
            "item": { "result_node": "nb1", "aux_graph": "ax1" }
          }
        ]
      }
    },
    "edge-source-has-unknown-infores": {
      "args": [
        { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb3"] } } },
        sourced_kgraph(),
        {},
        "nb1",
        ["nb2"],
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "analysis",
            "reason": "edge_source_has_unknown_infores",
            "agent": "infores:aragorn",
            "item": {
              "result_node": "nb1",
              "edges": [{ "edge": "eb3", "infores": "infores:not-a-real-source" }]
            }
          }
        ]
      }
    },
    "edges-missing-properties-are-listed": {
      "args": [
        { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1", "eb2", "eb3"] } } },
        {
          "nodes": {
            "nb1": { "name": "node 1" },
            "nb2": { "name": "node 2" }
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
            },
            "eb2": {
              "subject": "nb1",
              "predicate": "biolink:treats"
            },
            "eb3": {
              "subject": "nb1",
              "object": "nb2"
            }
          }
        },
        {},
        "nb1",
        ["nb2"],
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 5,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "analysis",
            "reason": "edge_is_missing_properties",
            "agent": "infores:aragorn",
            "item": {
              "result_node": "nb1",
              "edges": [
                { "edge": "eb3", "missing": ["predicate"] },
                { "edge": "eb2", "missing": ["object"] }
              ]
            }
          }
        ]
      }
    },
    "every-edge-with-unknown-infores-is-listed": {
      "args": [
        { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1", "eb2", "eb3"] } } },
        {
          "nodes": {
            "nb1": { "name": "node 1" },
            "nb2": { "name": "node 2" }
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
            },
            "eb2": {
              "subject": "nb1",
              "predicate": "biolink:treats",
              "object": "nb2",
              "sources": [
                {
                  "resource_id": "infores:not-a-real-source",
                  "resource_role": "primary_knowledge_source"
                }
              ]
            },
            "eb3": {
              "subject": "nb1",
              "predicate": "biolink:treats",
              "object": "nb2",
              "sources": [
                {
                  "resource_id": "infores:also-not-real",
                  "resource_role": "primary_knowledge_source"
                }
              ]
            }
          }
        },
        {},
        "nb1",
        ["nb2"],
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 5,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "analysis",
            "reason": "edge_source_has_unknown_infores",
            "agent": "infores:aragorn",
            "item": {
              "result_node": "nb1",
              "edges": [
                { "edge": "eb2", "infores": "infores:not-a-real-source" },
                { "edge": "eb3", "infores": "infores:also-not-real" }
              ]
            }
          }
        ]
      }
    },
    "edge-has-no-primary-source": {
      "args": [
        { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1", "eb2"] } } },
        {
          "nodes": {
            "nb1": { "name": "node 1" },
            "nb2": { "name": "node 2" }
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
            },
            "eb2": {
              "subject": "nb1",
              "predicate": "biolink:treats",
              "object": "nb2",
              "sources": [
                {
                  "resource_id": "infores:gtopdb",
                  "resource_role": "aggregator_knowledge_source"
                }
              ]
            }
          }
        },
        {},
        "nb1",
        ["nb2"],
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 5,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "analysis",
            "reason": "edge_has_no_primary_source",
            "agent": "infores:aragorn",
            "item": {
              "result_node": "nb1",
              "edges": [{ "edge": "eb2" }]
            }
          }
        ]
      }
    },
    "unknown-infores-and-no-primary-source-are-both-recorded": {
      "args": [
        { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1", "eb2", "eb3"] } } },
        {
          "nodes": {
            "nb1": { "name": "node 1" },
            "nb2": { "name": "node 2" }
          },
          "edges": {
            "eb1": {
              "subject": "nb1",
              "predicate": "biolink:treats",
              "object": "nb2",
              "sources": []
            },
            "eb2": {
              "subject": "nb1",
              "predicate": "biolink:treats",
              "object": "nb2",
              "sources": [
                {
                  "resource_id": "infores:not-a-real-source",
                  "resource_role": "primary_knowledge_source"
                }
              ]
            },
            "eb3": {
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
        {},
        "nb1",
        ["nb2"],
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 5,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "analysis",
            "reason": "edge_source_has_unknown_infores",
            "agent": "infores:aragorn",
            "item": {
              "result_node": "nb1",
              "edges": [{ "edge": "eb2", "infores": "infores:not-a-real-source" }]
            }
          },
          {
            "dropped": "analysis",
            "reason": "edge_has_no_primary_source",
            "agent": "infores:aragorn",
            "item": {
              "result_node": "nb1",
              "edges": [{ "edge": "eb1" }]
            }
          }
        ]
      }
    },
    "unexpected-exception": {
      "args": [
        { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } },
        sourced_kgraph(),
        {},
        "nb1",
        ["nb2"],
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _throwing_kedge_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "analysis",
            "reason": "unexpected_exception",
            "agent": "infores:aragorn",
            "item": {
              "result_node": "nb1",
              "exception": "RangeError: rule exploded\n"
                + "    at some_rule (file:///srv/lib/summarization/property-rules.mjs:42:7)"
            }
          }
        ]
      }
    },
    "trimmed-edge-is-recorded": {
      "args": [
        { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1", "eb2"] } } },
        {
          "nodes": {
            "nb1": { "name": "node 1" },
            "nb2": { "name": "node 2" }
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
            },
            "eb2": {
              "subject": "nb1",
              "predicate": "biolink:not_a_predicate",
              "object": "nb2"
            }
          }
        },
        {},
        "nb1",
        ["nb2"],
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [new SummaryPath(["nb1", eid, "nb2"])],
        "nodes": [
          { "id": "nb1", "transforms": ["node 1", "infores:aragorn"] },
          { "id": "nb2", "transforms": ["node 2", "infores:aragorn"] }
        ],
        "edges": {
          "base": { [eid]: _make_summary_edge(eid, "eb1", true) },
          "updates": [{ "id": eid, "transforms": ["biolink:treats", "infores:aragorn", "infores:gtopdb", "trusted"] }]
        },
        "scores": {},
        "errors": [
          {
            "dropped": "edge",
            "reason": "edge_has_non_biolink_predicate",
            "agent": "infores:aragorn",
            "item": { "edge": "eb2", "predicate": "biolink:not_a_predicate" }
          }
        ]
      }
    },
    "trimmed-edge-is-recorded-when-root-is-empty": {
      "args": [
        { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } },
        {
          "nodes": {
            "nb1": { "name": "node 1" },
            "nb2": { "name": "node 2" }
          },
          "edges": {
            "eb1": {
              "subject": "nb1",
              "predicate": "biolink:not_a_predicate",
              "object": "nb2"
            }
          }
        },
        {},
        "nb1",
        ["nb2"],
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 3,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "analysis",
            "reason": "analysis_construction_failed",
            "agent": "infores:aragorn",
            "item": { "result_node": "nb1" }
          },
          {
            "dropped": "edge",
            "reason": "edge_has_non_biolink_predicate",
            "agent": "infores:aragorn",
            "item": { "edge": "eb1", "predicate": "biolink:not_a_predicate" }
          }
        ]
      }
    },
    "trimmed-edge-is-recorded-when-analysis-is-dropped-later": {
      "args": [
        { "resource_id": "infores:aragorn", "edge_bindings": { "ab1": { "ids": ["eb1"] } } },
        {
          "nodes": {
            "nb1": { "name": "node 1" },
            "nb2": { "name": "node 2" },
            "nb2.1": { "name": "node 2.1" }
          },
          "edges": {
            "eb1": {
              "subject": "nb1",
              "predicate": "biolink:treats",
              "object": "nb2",
              "attributes": [
                {
                  "attribute_type_id": "biolink:support_graphs",
                  "value": [ "ax1" ]
                }
              ]
            },
            "eb2": {
              "subject": "nb1",
              "predicate": "biolink:treats",
              "object": "nb2.1"
            },
            "eb3": {
              "subject": "nb2.1",
              "predicate": "biolink:not_a_predicate",
              "object": "nb2"
            }
          }
        },
        { "ax1": { "edges": ["eb2", "eb3"] } },
        "nb1",
        ["nb2"],
        {
          "knode_rules": _name_and_agent_rules,
          "kedge_rules": _predicate_and_context_rules,
          "max_path_len": 5,
          "replace_indirect_edges": false
        },
        {},
        new Map()
      ],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "analysis",
            "reason": "support_graph_produced_no_paths",
            "agent": "infores:aragorn",
            "item": { "result_node": "nb1", "aux_graph": "ax1", "supported_edge": "eb1" }
          },
          {
            "dropped": "edge",
            "reason": "edge_has_non_biolink_predicate",
            "agent": "infores:aragorn",
            "item": { "edge": "eb3", "predicate": "biolink:not_a_predicate" }
          }
        ]
      }
    }
  });
}

function _test_gen_kedge_transforms() {
  return test.make_function_test({
    "multiple-bindings-share-summary-edge-id": {
      "args": [
        {
          "se1": { "metadata": { "edge_bindings": ["eb1", "eb2"] } }
        },
        sourced_kgraph(),
        _predicate_and_context_rules,
        { "agent": "ara1" }
      ],
      "expected": [
        { "id": "se1", "transforms": ["biolink:treats", "ara1", "infores:gtopdb", "trusted"] },
        { "id": "se1", "transforms": ["biolink:treats", "ara1", "infores:arax", "inferred"] }
      ]
    },
    "rules-get-the-edge-source-in-context": {
      "args": [
        {
          "se1": { "metadata": { "edge_bindings": ["eb1", "eb2"] } }
        },
        sourced_kgraph(),
        _source_rules,
        { "agent": "ara1" }
      ],
      "expected": [
        { "id": "se1", "transforms": [{ "edge": "eb1" }] },
        { "id": "se1", "transforms": [{ "edge": "eb2" }] }
      ]
    },
    "missing-infores": {
      "args": [
        {
          "se1": { "metadata": { "edge_bindings": ["eb1", "eb3"] } }
        },
        sourced_kgraph(),
        _predicate_and_context_rules,
        { "agent": "ara1" }
      ],
      "expected": InvalidEdgeSourcesError
    }
  });
}

function _test_make_error_fragment() {
  return test.make_function_test({
    "records-agent-and-drop": {
      "args": ["analysis", "edge_not_in_knowledge_graph", "infores:aragorn", { "result_node": "nb1", "edge": "eb9" }],
      "expected": {
        "agents": ["infores:aragorn"],
        "paths": [],
        "nodes": [],
        "edges": { "base": {}, "updates": [] },
        "scores": {},
        "errors": [
          {
            "dropped": "analysis",
            "reason": "edge_not_in_knowledge_graph",
            "agent": "infores:aragorn",
            "item": { "result_node": "nb1", "edge": "eb9" }
          }
        ]
      }
    }
  });
}

function _test_SummaryFragment() {
  return test.make_class_test({
    "defaults": {
      "class_constructor": {
        "args": [],
        "expected": {
          "agents": [],
          "paths": [],
          "nodes": [],
          "edges": { "base": {}, "updates": [] },
          "scores": {},
          "errors": []
        }
      },
      "steps": [
        { "method": "is_empty", "args": [], "expected": true }
      ]
    },
    "not-empty-with-nodes": {
      "class_constructor": {
        "args": [["infores:aragorn"], [], [{ "id": "nb1", "transforms": [] }]]
      },
      "steps": [
        { "method": "is_empty", "args": [], "expected": false }
      ]
    },
    "not-empty-with-edge-updates": {
      "class_constructor": {
        "args": [
          ["infores:aragorn"],
          [],
          [],
          new SummaryFragmentEdges({}, [{ "id": "se1", "transforms": [] }])
        ]
      },
      "steps": [
        { "method": "is_empty", "args": [], "expected": false }
      ]
    },
    "push-score-groups-by-result": {
      "class_constructor": { "args": [] },
      "steps": [
        { "method": "push_score", "args": ["r1", { "score": 1 }], "expected": undefined },
        { "method": "push_score", "args": ["r1", { "score": 2 }], "expected": undefined },
        { "method": "push_score", "args": ["r2", { "score": 3 }], "expected": undefined },
        {
          "get": "scores",
          "expected": {
            "r1": [{ "score": 1 }, { "score": 2 }],
            "r2": [{ "score": 3 }]
          }
        }
      ]
    },
    "push-agent-and-error": {
      "class_constructor": { "args": [] },
      "steps": [
        { "method": "push_agent", "args": ["infores:aragorn"], "expected": undefined },
        {
          "method": "push_error",
          "args": ["analysis", "edge_not_in_knowledge_graph", "infores:aragorn", { "result_node": "nb1", "edge": "eb8" }],
          "expected": undefined
        },
        {
          "method": "push_error",
          "args": ["analysis", "aux_graph_not_in_message", "infores:aragorn", { "result_node": "nb1", "aux_graph": "ax9" }],
          "expected": undefined
        },
        { "get": "agents", "expected": ["infores:aragorn"] },
        {
          "get": "errors",
          "expected": [
            {
              "dropped": "analysis",
              "reason": "edge_not_in_knowledge_graph",
              "agent": "infores:aragorn",
              "item": { "result_node": "nb1", "edge": "eb8" }
            },
            {
              "dropped": "analysis",
              "reason": "aux_graph_not_in_message",
              "agent": "infores:aragorn",
              "item": { "result_node": "nb1", "aux_graph": "ax9" }
            }
          ]
        }
      ]
    },
    "merge-combines-all-sections": {
      "class_constructor": {
        "args": [
          ["infores:aragorn"],
          [new SummaryPath(["nb1", "e1", "nb2"])],
          [{ "id": "nb1", "transforms": [] }],
          new SummaryFragmentEdges({ "e1": _make_summary_edge("e1", "eb1", true) }, [{ "id": "e1", "transforms": [] }]),
          { "r1": [{ "score": 1 }] },
          [
            {
              "dropped": "analysis",
              "reason": "edge_not_in_knowledge_graph",
              "agent": "infores:aragorn",
              "item": { "result_node": "nb1", "edge": "eb8" }
            }
          ]
        ]
      },
      "steps": [
        {
          "method": "merge",
          "args": [
            new SummaryFragment(
              ["infores:biothings-explorer"],
              [new SummaryPath(["nb1", "e2", "nb3"])],
              [{ "id": "nb3", "transforms": [] }],
              new SummaryFragmentEdges({ "e1": _make_summary_edge("e1", "eb2", false) }, [{ "id": "e2", "transforms": [] }]),
              { "r1": [{ "score": 2 }], "r2": [{ "score": 3 }] },
              [
                {
                  "dropped": "analysis",
                  "reason": "aux_graph_not_in_message",
                  "agent": "infores:biothings-explorer",
                  "item": { "result_node": "nb1", "aux_graph": "ax9" }
                }
              ]
            )
          ],
          "expected": {
            "agents": ["infores:aragorn", "infores:biothings-explorer"],
            "paths": [new SummaryPath(["nb1", "e1", "nb2"]), new SummaryPath(["nb1", "e2", "nb3"])],
            "nodes": [{ "id": "nb1", "transforms": [] }, { "id": "nb3", "transforms": [] }],
            "edges": {
              "base": {
                "e1": _merged_summary_edge("e1", ["eb1", "eb2"], true)
              },
              "updates": [{ "id": "e1", "transforms": [] }, { "id": "e2", "transforms": [] }]
            },
            "scores": { "r1": [{ "score": 1 }, { "score": 2 }], "r2": [{ "score": 3 }] },
            "errors": [
              {
                "dropped": "analysis",
                "reason": "edge_not_in_knowledge_graph",
                "agent": "infores:aragorn",
                "item": { "result_node": "nb1", "edge": "eb8" }
              },
              {
                "dropped": "analysis",
                "reason": "aux_graph_not_in_message",
                "agent": "infores:biothings-explorer",
                "item": { "result_node": "nb1", "aux_graph": "ax9" }
              }
            ]
          }
        }
      ]
    }
  });
}

function _test_SummaryFragmentEdges() {
  return test.make_class_test({
    "defaults": {
      "class_constructor": {
        "args": [],
        "expected": { "base": {}, "updates": [] }
      },
      "steps": [
        { "method": "is_empty", "args": [], "expected": true }
      ]
    },
    "not-empty-with-base": {
      "class_constructor": {
        "args": [{ "e1": _make_summary_edge("e1", "eb1", true) }]
      },
      "steps": [
        { "method": "is_empty", "args": [], "expected": false }
      ]
    },
    "not-empty-with-updates": {
      "class_constructor": {
        "args": [{}, [{ "id": "e1", "transforms": [] }]]
      },
      "steps": [
        { "method": "is_empty", "args": [], "expected": false }
      ]
    },
    "merge-existing-edge-and-appends-updates": {
      "class_constructor": {
        "args": [
          { "e1": _make_summary_edge("e1", "eb1", false) },
          [{ "id": "e1", "transforms": [] }]
        ]
      },
      "steps": [
        {
          "method": "merge",
          "args": [
            new SummaryFragmentEdges(
              { "e1": _make_summary_edge("e1", "eb2", true) },
              [{ "id": "e1", "transforms": ["x"] }]
            )
          ],
          "expected": {
            "base": { "e1": _merged_summary_edge("e1", ["eb1", "eb2"], true, false) },
            "updates": [{ "id": "e1", "transforms": [] }, { "id": "e1", "transforms": ["x"] }]
          }
        }
      ]
    }
  });
}

function _test_make_fragment_config() {
  return test.make_function_test({
    "derives-max-path-len-from-hops": {
      "args": [
        _name_and_agent_rules,
        _predicate_and_context_rules,
        { "max_hops": 2, "replace_indirect_edges": true }
      ],
      "expected": {
        "knode_rules": _name_and_agent_rules,
        "kedge_rules": _predicate_and_context_rules,
        "max_path_len": 5,
        "replace_indirect_edges": true
      }
    }
  });
}

function _test_get_result_endpoints() {
  return test.make_function_test({
    "single-end": {
      "args": [
        { "node_bindings": { "sn": { "ids": ["nb1"] }, "on": { "ids": ["nb2"] } } },
        "sn",
        "on",
        simple_kgraph()
      ],
      "expected": ["nb1", ["nb2"]]
    },
    "multiple-ends": {
      "args": [
        { "node_bindings": { "sn": { "ids": ["nb1"] }, "on": { "ids": ["nb2", "nb2.1"] } } },
        "sn",
        "on",
        dead_support_kgraph()
      ],
      "expected": ["nb1", ["nb2", "nb2.1"]]
    },
    "missing-start-key": {
      "args": [
        { "node_bindings": { "on": { "ids": ["nb2"] } } },
        "sn",
        "on",
        simple_kgraph()
      ],
      "expected": NodeBindingNotFoundError
    },
    "missing-end-key": {
      "args": [
        { "node_bindings": { "sn": { "ids": ["nb1"] } } },
        "sn",
        "on",
        simple_kgraph()
      ],
      "expected": NodeBindingNotFoundError
    }
  });
}

function _test_flatten_binding() {
  return test.make_function_test({
    "single-binding": {
      "args": [
        { "node_bindings": { "sn": { "ids": ["nb1"] }, "on": { "ids": ["nb2"] } } },
        "sn",
        simple_kgraph()
      ],
      "expected": ["nb1"]
    },
    "multiple-bindings": {
      "args": [
        { "node_bindings": { "on": { "ids": ["nb2", "nb2.1"] } } },
        "on",
        dead_support_kgraph()
      ],
      "expected": ["nb2", "nb2.1"]
    },
    "trapi-1.6-single-binding": {
      "args": [
        {
          "node_bindings": {
            "sn": [{ "id": "nb1", "attributes": [] }],
            "on": [{ "id": "nb2", "attributes": [] }]
          }
        },
        "sn",
        simple_kgraph()
      ],
      "expected": ["nb1"]
    },
    "trapi-1.6-multiple-bindings": {
      "args": [
        {
          "node_bindings": {
            "on": [
              { "id": "nb2", "attributes": [] },
              { "id": "nb2.1", "attributes": [] }
            ]
          }
        },
        "on",
        dead_support_kgraph()
      ],
      "expected": ["nb2", "nb2.1"]
    },
    "trapi-1.6-empty-bindings": {
      "args": [
        { "node_bindings": { "sn": [] } },
        "sn",
        simple_kgraph()
      ],
      "expected": NodeBindingNotFoundError
    },
    "missing-key": {
      "args": [
        { "node_bindings": { "on": { "ids": ["nb2"] } } },
        "sn",
        simple_kgraph()
      ],
      "expected": NodeBindingNotFoundError
    },
    "empty-bindings": {
      "args": [
        { "node_bindings": { "sn": { "ids": [] } } },
        "sn",
        simple_kgraph()
      ],
      "expected": NodeBindingNotFoundError
    },
    "binding-without-ids": {
      "args": [
        { "node_bindings": { "sn": {} } },
        "sn",
        simple_kgraph()
      ],
      "expected": NodeBindingNotFoundError
    },
    "binding-not-in-kgraph": {
      "args": [
        { "node_bindings": { "sn": { "ids": ["nb-missing"] } } },
        "sn",
        simple_kgraph()
      ],
      "expected": NodeBindingNotFoundError
    }
  });
}

function _test_get_result_scoring_components() {
  return test.make_function_test({
    "with-components-and-score": {
      "args": [
        {
          "ordering_components": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0 },
          "normalized_score": 0.7
        }
      ],
      "expected": { "confidence": 1, "novelty": 0.5, "clinical_evidence": 0, "normalized_score": 0.7 }
    },
    "defaults-when-missing": {
      "args": [{}],
      "expected": { "confidence": 0, "novelty": 0, "clinical_evidence": 0, "normalized_score": 0 }
    }
  });
}

function _test_make_knode_transform() {
  return test.make_function_test({
    "applies-rules-with-context": {
      "args": [
        "nb1",
        { "name": "node 1" },
        _name_and_agent_rules,
        { "agent": "ara1" }
      ],
      "expected": {
        "id": "nb1",
        "transforms": ["node 1", "ara1"]
      }
    },
    "rules-get-the-node-source-in-context": {
      "args": [
        "nb1",
        { "name": "node 1" },
        _source_rules,
        { "agent": "ara1" }
      ],
      "expected": {
        "id": "nb1",
        "transforms": [{ "node": "nb1" }]
      }
    },
    "no-rules": {
      "args": [
        "nb1",
        { "name": "node 1" },
        () => [],
        { "agent": "ara1" }
      ],
      "expected": {
        "id": "nb1",
        "transforms": []
      }
    }
  });
}

function _test_make_kedge_transform() {
  return test.make_function_test({
    "extends-context-with-provenance": {
      "args": [
        "se1",
        {
          "subject": "nb1",
          "predicate": "biolink:treats",
          "object": "nb2",
          "sources": [
            { "resource_id": "infores:gtopdb", "resource_role": "primary_knowledge_source" }
          ],
          "knowledge_level": "knowledge_assertion"
        },
        _predicate_and_context_rules,
        { "agent": "ara1" }
      ],
      "expected": {
        "id": "se1",
        "transforms": ["biolink:treats", "ara1", "infores:gtopdb", "trusted"]
      }
    },
    "falls-back-to-catalog-knowledge-level": {
      "args": [
        "se1",
        {
          "subject": "nb1",
          "predicate": "biolink:treats",
          "object": "nb2",
          "sources": [
            { "resource_id": "infores:arax", "resource_role": "primary_knowledge_source" }
          ],
          "attributes": []
        },
        _predicate_and_context_rules,
        { "agent": "ara1" }
      ],
      "expected": {
        "id": "se1",
        "transforms": ["biolink:treats", "ara1", "infores:arax", "inferred"]
      }
    },
    "missing-infores": {
      "args": [
        "se1",
        {
          "subject": "nb1",
          "predicate": "biolink:treats",
          "object": "nb2",
          "sources": [
            { "resource_id": "infores:not-a-real-source", "resource_role": "primary_knowledge_source" }
          ],
          "attributes": []
        },
        _predicate_and_context_rules,
        { "agent": "ara1" }
      ],
      "expected": MissingInforesError
    },
    "no-primary-source": {
      "args": [
        "se1",
        {
          "subject": "nb1",
          "predicate": "biolink:treats",
          "object": "nb2",
          "sources": []
        },
        _predicate_and_context_rules,
        { "agent": "ara1" }
      ],
      "expected": trapi.MissingPrimarySourceError
    }
  });
}

function _test_get_knowledge_level() {
  return test.make_function_test({
    "text-mining-agent": {
      "args": [
        {
          "subject": "nb1",
          "predicate": "biolink:treats",
          "object": "nb2",
          "agent_type": "text_mining_agent",
          "knowledge_level": "knowledge_assertion"
        },
        { "knowledge_level": "trusted" }
      ],
      "expected": "ml"
    },
    "knowledge-assertion": {
      "args": [
        {
          "subject": "nb1",
          "predicate": "biolink:treats",
          "object": "nb2",
          "agent_type": "manual_agent",
          "knowledge_level": "knowledge_assertion"
        },
        { "knowledge_level": "unknown" }
      ],
      "expected": "trusted"
    },
    "not-provided": {
      "args": [
        {
          "subject": "nb1",
          "predicate": "biolink:treats",
          "object": "nb2",
          "knowledge_level": "not_provided"
        },
        { "knowledge_level": "trusted" }
      ],
      "expected": "unknown"
    },
    "other-knowledge-level": {
      "args": [
        {
          "subject": "nb1",
          "predicate": "biolink:treats",
          "object": "nb2",
          "knowledge_level": "prediction"
        },
        { "knowledge_level": "trusted" }
      ],
      "expected": "inferred"
    },
    "trapi-1.6-text-mining-agent-attribute": {
      "args": [
        {
          "subject": "nb1",
          "predicate": "biolink:treats",
          "object": "nb2",
          "attributes": [
            { "attribute_type_id": "biolink:agent_type", "value": "text_mining_agent" },
            { "attribute_type_id": "biolink:knowledge_level", "value": "knowledge_assertion" }
          ]
        },
        { "knowledge_level": "trusted" }
      ],
      "expected": "ml"
    },
    "trapi-1.6-knowledge-level-attribute": {
      "args": [
        {
          "subject": "nb1",
          "predicate": "biolink:treats",
          "object": "nb2",
          "attributes": [
            { "attribute_type_id": "biolink:agent_type", "value": "manual_agent" },
            { "attribute_type_id": "biolink:knowledge_level", "value": "prediction" }
          ]
        },
        { "knowledge_level": "trusted" }
      ],
      "expected": "inferred"
    },
    "no-knowledge-level-uses-provenance": {
      "args": [
        {
          "subject": "nb1",
          "predicate": "biolink:treats",
          "object": "nb2"
        },
        { "knowledge_level": "trusted" }
      ],
      "expected": "trusted"
    }
  });
}
