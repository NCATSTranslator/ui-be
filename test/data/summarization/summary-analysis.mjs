export { suite }

import * as test from "#test/lib/common.mjs";
import * as bl from "#lib/biolink-model.mjs";
import {
  biolink_config,
  simple_kgraph,
  with_support_kgraph,
  with_nested_support_kgraph,
  dead_support_kgraph
} from "#test/data/summarization/kgraphs.mjs";
import {
  analysis_to_summary_analysis,
  gen_analysis_paths,
  MissingSupportPathsError,
  EmptyRootGraphError,
  IncompleteEdgesError
} from "#lib/summarization/summary-analysis.mjs";
import { SummaryEdge } from "#lib/summarization/SummaryEdge.mjs";
import { SummaryPath } from "#lib/summarization/SummaryPath.mjs";
import * as id from "#lib/summarization/identifiers.mjs";

const suite = {
  tests: {
    analysis_to_summary_analysis: _test_analysis_to_summary_analysis(),
    gen_analysis_paths: _test_gen_analysis_paths(),
    summary_analysis_to_summary_paths_and_edges: await _test_summary_analysis_to_summary_paths_and_edges()
  }
};

function _test_analysis_to_summary_analysis() {
  return test.make_function_test({
    "simple": {
      "args": [
        {
          "edge_bindings": {
            "ab1": { "ids": ["eb1"] }
          }
        },
        simple_kgraph(),
        {}
      ],
      "expected": {
        "type": "edge",
        "score": 0,
        "root": {
          "id": "root",
          "_edge_ids": ["eb1"]
        },
        "node_ids": ["nb1", "nb2"],
        "removed_edge_ids": [],
        "_graphs": {
          "root": {
            "id": "root",
            "_edge_ids": ["eb1"]
          }
        },
        "_edges": {
          "eb1": {
            "id": "eb1",
            "_graph_ids": []
          }
        }
      },
      "config_loader": () => bl.load_biolink(biolink_config()),
    },
    "trapi-1.6-edge-bindings": {
      "args": [
        {
          "edge_bindings": {
            "ab1": [{ "id": "eb1", "attributes": [] }]
          }
        },
        simple_kgraph(),
        {}
      ],
      "expected": {
        "type": "edge",
        "score": 0,
        "root": {
          "id": "root",
          "_edge_ids": ["eb1"]
        },
        "node_ids": ["nb1", "nb2"],
        "removed_edge_ids": [],
        "_graphs": {
          "root": {
            "id": "root",
            "_edge_ids": ["eb1"]
          }
        },
        "_edges": {
          "eb1": {
            "id": "eb1",
            "_graph_ids": []
          }
        }
      },
      "config_loader": () => bl.load_biolink(biolink_config()),
    },
    "with-support": {
      "args": [
        {
          "edge_bindings": {
            "ab1": { "ids": ["eb1"] }
          }
        },
        with_support_kgraph(),
        {
          "ax1": {
            "edges": [
              "eb2",
              "eb3"
            ]
          }
        }
      ],
      "expected": {
        "type": "edge",
        "score": 0,
        "root": {
          "id": "root",
          "_edge_ids": ["eb1"]
        },
        "node_ids": ["nb1", "nb2", "nb2.1"],
        "removed_edge_ids": [],
        "_graphs": {
          "root": {
            "id": "root",
            "_edge_ids": ["eb1"]
          },
          "ax1": {
            "id": "ax1",
            "_edge_ids": ["eb2", "eb3"]
          }
        },
        "_edges": {
          "eb1": {
            "id": "eb1",
            "_graph_ids": ["ax1"]
          },
          "eb2": {
            "id": "eb2",
            "_graph_ids": []
          },
          "eb3": {
            "id": "eb3",
            "_graph_ids": []
          }
        }
      },
      "config_loader": () => bl.load_biolink(biolink_config()),
    },
    "with-nested-support": {
      "args": [
        {
          "edge_bindings": {
            "ab1": { "ids": ["eb1", "eb2"] }
          }
        },
        with_nested_support_kgraph(),
        {
          "ax1": {
            "edges": [
              "ax1-eb1",
              "ax1-eb2"
            ]
          },
          "ax2": {
            "edges": [
              "ax1-eb1",
              "ax2-eb1"
            ]
          },
          "ax3": {
            "edges": [
              "ax3-eb1",
              "ax3-eb2",
              "ax3-eb3"
            ]
          },
          "ax4": {
            "edges": [
              "ax4-eb1",
              "ax4-eb2"
            ]
          }
        }
      ],
      "expected": {
        "type": "edge",
        "score": 0,
        "root": {
          "id": "root",
          "_edge_ids": ["eb1", "eb2"]
        },
        "node_ids": ["answer-2", "target", "answer-1", "nb3", "nb2", "nb1", "nb2.1"],
        "removed_edge_ids": [],
        "_graphs": {
          "root": {
            "id": "root",
            "_edge_ids": ["eb1", "eb2"]
          },
          "ax1": {
            "id": "ax1",
            "_edge_ids": ["ax1-eb1", "ax1-eb2"]
          },
          "ax2": {
            "id": "ax2",
            "_edge_ids": ["ax1-eb1", "ax2-eb1"]
          },
          "ax3": {
            "id": "ax3",
            "_edge_ids": ["ax3-eb1", "ax3-eb2", "ax3-eb3"]
          },
          "ax4": {
            "id": "ax4",
            "_edge_ids": ["ax4-eb1", "ax4-eb2"]
          }
        },
        "_edges": {
          "eb1": {
            "id": "eb1",
            "_graph_ids": ["ax1", "ax2"]
          },
          "eb2": {
            "id": "eb2",
            "_graph_ids": ["ax3"]
          },
          "ax1-eb1": {
            "id": "ax1-eb1",
            "_graph_ids": []
          },
          "ax1-eb2": {
            "id": "ax1-eb2",
            "_graph_ids": []
          },
          "ax2-eb1": {
            "id": "ax2-eb1",
            "_graph_ids": []
          },
          "ax3-eb1": {
            "id": "ax3-eb1",
            "_graph_ids": []
          },
          "ax3-eb2": {
            "id": "ax3-eb2",
            "_graph_ids": ["ax4"]
          },
          "ax3-eb3": {
            "id": "ax3-eb3",
            "_graph_ids": []
          },
          "ax4-eb1": {
            "id": "ax4-eb1",
            "_graph_ids": []
          },
          "ax4-eb2": {
            "id": "ax4-eb2",
            "_graph_ids": []
          }
        }
      },
      "config_loader": () => bl.load_biolink(biolink_config()),
    },
    "non-biolink-edge-is-trimmed-from-root": {
      "args": [
        {
          "edge_bindings": {
            "ab1": { "ids": ["eb1", "eb2"] }
          }
        },
        {
          "nodes": {
            "nb1": { "name": "node 1" },
            "nb2": { "name": "node 2" },
            "nb3": { "name": "node 3" }
          },
          "edges": {
            "eb1": {
              "subject": "nb1",
              "predicate": "biolink:treats",
              "object": "nb2"
            },
            "eb2": {
              "subject": "nb1",
              "predicate": "biolink:not_a_predicate",
              "object": "nb3"
            }
          }
        },
        {}
      ],
      "expected": {
        "type": "edge",
        "score": 0,
        "root": {
          "id": "root",
          "_edge_ids": ["eb1"]
        },
        "node_ids": ["nb1", "nb3", "nb2"],
        "removed_edge_ids": ["eb2"],
        "_graphs": {
          "root": {
            "id": "root",
            "_edge_ids": ["eb1"]
          }
        },
        "_edges": {
          "eb1": {
            "id": "eb1",
            "_graph_ids": []
          }
        }
      },
      "config_loader": () => bl.load_biolink(biolink_config()),
    },
    "non-biolink-edge-is-trimmed-from-support-graph": {
      "args": [
        {
          "edge_bindings": {
            "ab1": { "ids": ["eb1"] }
          }
        },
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
        {
          "ax1": {
            "edges": [
              "eb2",
              "eb3"
            ]
          }
        }
      ],
      "expected": {
        "type": "edge",
        "score": 0,
        "root": {
          "id": "root",
          "_edge_ids": ["eb1"]
        },
        "node_ids": ["nb1", "nb2", "nb2.1"],
        "removed_edge_ids": ["eb3"],
        "_graphs": {
          "root": {
            "id": "root",
            "_edge_ids": ["eb1"]
          },
          "ax1": {
            "id": "ax1",
            "_edge_ids": ["eb2"]
          }
        },
        "_edges": {
          "eb1": {
            "id": "eb1",
            "_graph_ids": ["ax1"]
          },
          "eb2": {
            "id": "eb2",
            "_graph_ids": []
          }
        }
      },
      "config_loader": () => bl.load_biolink(biolink_config()),
    },
    "trimmed-root-with-leftover-support-is-dropped": {
      "args": [
        {
          "edge_bindings": {
            "ab1": { "ids": ["eb1"] }
          }
        },
        {
          "nodes": {
            "nb1": { "name": "node 1" },
            "nb2": { "name": "node 2" },
            "nb2.1": { "name": "node 2.1" }
          },
          "edges": {
            "eb1": {
              "subject": "nb1",
              "predicate": "biolink:not_a_predicate",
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
              "predicate": "biolink:subclass_of",
              "object": "nb2"
            }
          }
        },
        {
          "ax1": {
            "edges": [
              "eb2",
              "eb3"
            ]
          }
        }
      ],
      "expected": EmptyRootGraphError,
      "config_loader": () => bl.load_biolink(biolink_config()),
    },
    "collapsed-root-with-no-support-edges-is-dropped": {
      "args": [
        {
          "edge_bindings": {
            "ab1": { "ids": ["eb1"] }
          }
        },
        {
          "nodes": {
            "nb1": { "name": "node 1" },
            "nb2": { "name": "node 2" }
          },
          "edges": {
            "eb1": {
              "subject": "nb1",
              "predicate": "biolink:related_to",
              "object": "nb2",
              "attributes": [
                {
                  "attribute_type_id": "biolink:support_graphs",
                  "value": [ "ax1" ]
                }
              ]
            }
          }
        },
        {
          "ax1": {
            "edges": []
          }
        }
      ],
      "expected": EmptyRootGraphError,
      "config_loader": () => bl.load_biolink(biolink_config()),
    },
    "edge-with-missing-properties-fails-the-analysis": {
      "args": [
        {
          "edge_bindings": {
            "ab1": { "ids": ["eb1", "eb2"] }
          }
        },
        {
          "nodes": {
            "nb1": { "name": "node 1" },
            "nb2": { "name": "node 2" }
          },
          "edges": {
            "eb1": { "subject": "nb1", "predicate": "biolink:treats", "object": "nb2" },
            "eb2": { "subject": "nb1", "predicate": "biolink:treats" }
          }
        },
        {}
      ],
      "expected": IncompleteEdgesError,
      "config_loader": () => bl.load_biolink(biolink_config()),
    }
  });
}

function _test_gen_analysis_paths() {
  return test.make_function_test({
    "simple": {
      "args": [
        _simple_summary_analysis(),
        simple_kgraph(),
        "nb1",
        ["nb2"],
        4
      ],
      "expected": {
        "root": [["nb1", "eb1", "nb2"]]
      }
    },
    "with-support": {
      "args": [
        _with_support_summary_analysis(),
        with_support_kgraph(),
        "nb1",
        ["nb2"],
        4
      ],
      "expected": {
        "root": [["nb1", "eb1", "nb2"]],
        "ax1": [["nb1", "eb2", "nb2.1", "eb3", "nb2"]]
      }
    },
    "with-nested-support": {
      "args": [
        _with_nested_support_summary_analysis(),
        with_nested_support_kgraph(),
        "target",
        ["answer-1", "answer-2"],
        4
      ],
      "expected": {
        "root": [
          ["target", "eb1", "answer-1"],
          ["target", "eb2", "answer-2"]
        ],
        "ax1": [["target", "ax1-eb2", "nb1", "ax1-eb1", "answer-1"]],
        "ax2": [["target", "ax2-eb1", "nb1", "ax1-eb1", "answer-1"]],
        "ax3": [["target", "ax3-eb3", "nb3", "ax3-eb2", "nb2", "ax3-eb1", "answer-2"]],
        "ax4": [["nb3", "ax4-eb2", "nb2.1", "ax4-eb1", "nb2"]]
      }
    },
    "start-node-has-no-edge-in-root-graph": {
      "args": [
        test.make_lazy({
          call: analysis_to_summary_analysis,
          args: [
            {
              "edge_bindings": {
                "ab1": { "ids": ["eb3"] }
              }
            },
            with_support_kgraph(),
            {}
          ]
        }),
        with_support_kgraph(),
        "nb1",
        ["nb2"],
        4
      ],
      "expected": {
        "root": []
      }
    },
    "start-node-has-no-edge-in-support-graph": {
      "args": [
        test.make_lazy({
          call: analysis_to_summary_analysis,
          args: [
            {
              "edge_bindings": {
                "ab1": { "ids": ["eb1"] }
              }
            },
            with_support_kgraph(),
            {
              "ax1": {
                "edges": [
                  "eb3"
                ]
              }
            }
          ]
        }),
        with_support_kgraph(),
        "nb1",
        ["nb2"],
        4
      ],
      "expected": {
        "root": [["nb1", "eb1", "nb2"]],
        "ax1": []
      }
    },
    "parallel-edges-on-final-hop-each-produce-a-path": {
      "args": [
        test.make_lazy({
          call: analysis_to_summary_analysis,
          args: [
            {
              "edge_bindings": {
                "ab1": { "ids": ["eb1", "eb2"] }
              }
            },
            {
              "nodes": {
                "nb1": { "name": "node 1" },
                "nb2": { "name": "node 2" }
              },
              "edges": {
                "eb1": { "subject": "nb1", "predicate": "biolink:treats", "object": "nb2" },
                "eb2": { "subject": "nb1", "predicate": "biolink:treats", "object": "nb2" }
              }
            },
            {}
          ]
        }),
        {
          "nodes": {
            "nb1": { "name": "node 1" },
            "nb2": { "name": "node 2" }
          },
          "edges": {
            "eb1": { "subject": "nb1", "predicate": "biolink:treats", "object": "nb2" },
            "eb2": { "subject": "nb1", "predicate": "biolink:treats", "object": "nb2" }
          }
        },
        "nb1",
        ["nb2"],
        3
      ],
      "expected": {
        "root": [
          ["nb1", "eb1", "nb2"],
          ["nb1", "eb2", "nb2"]
        ]
      }
    },
    "final-hop-edges-to-different-end-nodes-produce-separate-paths": {
      "args": [
        test.make_lazy({
          call: analysis_to_summary_analysis,
          args: [
            {
              "edge_bindings": {
                "ab1": { "ids": ["eb1", "eb2"] }
              }
            },
            {
              "nodes": {
                "nb1": { "name": "node 1" },
                "nb2": { "name": "node 2" },
                "nb3": { "name": "node 3" }
              },
              "edges": {
                "eb1": { "subject": "nb1", "predicate": "biolink:treats", "object": "nb2" },
                "eb2": { "subject": "nb1", "predicate": "biolink:treats", "object": "nb3" }
              }
            },
            {}
          ]
        }),
        {
          "nodes": {
            "nb1": { "name": "node 1" },
            "nb2": { "name": "node 2" },
            "nb3": { "name": "node 3" }
          },
          "edges": {
            "eb1": { "subject": "nb1", "predicate": "biolink:treats", "object": "nb2" },
            "eb2": { "subject": "nb1", "predicate": "biolink:treats", "object": "nb3" }
          }
        },
        "nb1",
        ["nb2", "nb3"],
        3
      ],
      "expected": {
        "root": [
          ["nb1", "eb1", "nb2"],
          ["nb1", "eb2", "nb3"]
        ]
      }
    },
    "support-graph-of-second-parallel-final-hop-edge-is-generated": {
      "args": [
        test.make_lazy({
          call: analysis_to_summary_analysis,
          args: [
            {
              "edge_bindings": {
                "ab1": { "ids": ["eb1", "eb2"] }
              }
            },
            {
              "nodes": {
                "nb1": { "name": "node 1" },
                "nb2": { "name": "node 2" }
              },
              "edges": {
                "eb1": { "subject": "nb1", "predicate": "biolink:treats", "object": "nb2" },
                "eb2": { "subject": "nb1", "predicate": "biolink:treats", "object": "nb2", "attributes": [{ "attribute_type_id": "biolink:support_graphs", "value": ["ax1"] }] },
                "eb3": { "subject": "nb1", "predicate": "biolink:treats", "object": "nb2" }
              }
            },
            { "ax1": { "edges": ["eb3"] } }
          ]
        }),
        {
          "nodes": {
            "nb1": { "name": "node 1" },
            "nb2": { "name": "node 2" }
          },
          "edges": {
            "eb1": { "subject": "nb1", "predicate": "biolink:treats", "object": "nb2" },
            "eb2": { "subject": "nb1", "predicate": "biolink:treats", "object": "nb2", "attributes": [{ "attribute_type_id": "biolink:support_graphs", "value": ["ax1"] }] },
            "eb3": { "subject": "nb1", "predicate": "biolink:treats", "object": "nb2" }
          }
        },
        "nb1",
        ["nb2"],
        3
      ],
      "expected": {
        "root": [
          ["nb1", "eb1", "nb2"],
          ["nb1", "eb2", "nb2"]
        ],
        "ax1": [["nb1", "eb3", "nb2"]]
      }
    },
    "path-is-not-extended-past-the-limit-through-an-end-node": {
      "args": [
        test.make_lazy({
          call: analysis_to_summary_analysis,
          args: [
            {
              "edge_bindings": {
                "ab1": { "ids": ["eb1", "eb2"] }
              }
            },
            {
              "nodes": {
                "nb1": { "name": "node 1" },
                "nb2": { "name": "node 2" },
                "nb3": { "name": "node 3" }
              },
              "edges": {
                "eb1": { "subject": "nb1", "predicate": "biolink:treats", "object": "nb2" },
                "eb2": { "subject": "nb2", "predicate": "biolink:treats", "object": "nb3" }
              }
            },
            {}
          ]
        }),
        {
          "nodes": {
            "nb1": { "name": "node 1" },
            "nb2": { "name": "node 2" },
            "nb3": { "name": "node 3" }
          },
          "edges": {
            "eb1": { "subject": "nb1", "predicate": "biolink:treats", "object": "nb2" },
            "eb2": { "subject": "nb2", "predicate": "biolink:treats", "object": "nb3" }
          }
        },
        "nb1",
        ["nb2", "nb3"],
        3
      ],
      "expected": {
        "root": [["nb1", "eb1", "nb2"]]
      }
    }
  });
}

async function _test_summary_analysis_to_summary_paths_and_edges() {
  return test.make_function_test({
    simple: __simple_test_case(),
    with_support: __with_support_test_case(),
    support_graph_with_no_paths_fails_the_analysis: __dead_support_test_case(),
    with_nested_support: await __with_nested_support_test_case(),
    with_nested_support_sharing_an_eid_cache: await __with_nested_support_test_case(new Map()),
    compress_simple: {
      args: [
        _simple_summary_analysis(),
        _simple_analysis_paths(),
        simple_kgraph(),
        true
      ],
      expected: [
        [
          {
            "id": "772682cb",
            "score": 0,
            "subgraph": [
              "nb1",
              "20c21303",
              "nb2"
            ],
            "aras": []
          }
        ],
        {
          "20c21303": {
            "id": "20c21303",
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
            "metadata": {
              "edge_bindings": [
                "eb1"
              ],
              "inverted_id": null,
              "is_root": true
            },
            "trials": [],
            "drug_labels": [],
            "source_time": null
          }
        }
      ]
    },
    compress_with_support_replaces_supported_edge: {
      args: [
        _with_support_summary_analysis(),
        _with_support_analysis_paths(),
        with_support_kgraph(),
        true
      ],
      expected: [
        [
          {
            "id": "3bdd57a8",
            "score": 0,
            "subgraph": [
              "nb1",
              "ef66c744",
              "nb2.1",
              "59de6b3a",
              "nb2"
            ],
            "aras": []
          }
        ],
        {
          "ef66c744": {
            "id": "ef66c744",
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
            "metadata": {
              "edge_bindings": [
                "eb2"
              ],
              "inverted_id": null,
              "is_root": true
            },
            "trials": [],
            "drug_labels": [],
            "source_time": null
          },
          "59de6b3a": {
            "id": "59de6b3a",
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
            "metadata": {
              "edge_bindings": [
                "eb3"
              ],
              "inverted_id": null,
              "is_root": true
            },
            "trials": [],
            "drug_labels": [],
            "source_time": null
          }
        }
      ]
    },
    compress_with_nested_support_expands_every_level: {
      config_loader: () => bl.load_biolink(biolink_config()),
      args: [
        _with_nested_support_summary_analysis(),
        _with_nested_support_analysis_paths(),
        with_nested_support_kgraph(),
        true
      ],
      expected: [
        [
          {
            "id": "4a462738",
            "score": 0,
            "subgraph": [
              "target",
              "18dacd2a",
              "nb1",
              "cef6f110",
              "answer-1"
            ],
            "aras": []
          },
          {
            "id": "2ef6ba97",
            "score": 0,
            "subgraph": [
              "target",
              "24b56ec2",
              "nb1",
              "cef6f110",
              "answer-1"
            ],
            "aras": []
          },
          {
            "id": "2bd5f37a",
            "score": 0,
            "subgraph": [
              "target",
              "0dd6dbc7",
              "nb3",
              "98235736",
              "nb2.1",
              "aec9727e",
              "nb2",
              "6fe7cd1a",
              "answer-2"
            ],
            "aras": []
          }
        ],
        {
          "98235736": {
            "id": "98235736",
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
            "metadata": {
              "edge_bindings": [
                "ax4-eb2"
              ],
              "inverted_id": "2f249e02",
              "is_root": true
            },
            "trials": [],
            "drug_labels": [],
            "source_time": null
          },
          "18dacd2a": {
            "id": "18dacd2a",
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
            "metadata": {
              "edge_bindings": [
                "ax1-eb2"
              ],
              "inverted_id": "29172243",
              "is_root": true
            },
            "trials": [],
            "drug_labels": [],
            "source_time": null
          },
          "cef6f110": {
            "id": "cef6f110",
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
            "metadata": {
              "edge_bindings": [
                "ax1-eb1"
              ],
              "inverted_id": "e9b0db54",
              "is_root": true
            },
            "trials": [],
            "drug_labels": [],
            "source_time": null
          },
          "24b56ec2": {
            "id": "24b56ec2",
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
            "metadata": {
              "edge_bindings": [
                "ax2-eb1"
              ],
              "inverted_id": "3cdc57d0",
              "is_root": true
            },
            "trials": [],
            "drug_labels": [],
            "source_time": null
          },
          "0dd6dbc7": {
            "id": "0dd6dbc7",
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
            "metadata": {
              "edge_bindings": [
                "ax3-eb3"
              ],
              "inverted_id": "b336b588",
              "is_root": true
            },
            "trials": [],
            "drug_labels": [],
            "source_time": null
          },
          "aec9727e": {
            "id": "aec9727e",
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
            "metadata": {
              "edge_bindings": [
                "ax4-eb1"
              ],
              "inverted_id": "45186a37",
              "is_root": true
            },
            "trials": [],
            "drug_labels": [],
            "source_time": null
          },
          "6fe7cd1a": {
            "id": "6fe7cd1a",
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
            "metadata": {
              "edge_bindings": [
                "ax3-eb1"
              ],
              "inverted_id": "7565d960",
              "is_root": true
            },
            "trials": [],
            "drug_labels": [],
            "source_time": null
          }
        }
      ]
    },
    compress_path_binding_scores_paths: {
      args: [
        _path_binding_summary_analysis(),
        _path_binding_analysis_paths(),
        with_support_kgraph(),
        true
      ],
      expected: [
        [
          {
            "id": "3bdd57a8",
            "score": 0.9,
            "subgraph": [
              "nb1",
              "ef66c744",
              "nb2.1",
              "59de6b3a",
              "nb2"
            ],
            "aras": []
          }
        ],
        {
          "ef66c744": {
            "id": "ef66c744",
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
            "metadata": {
              "edge_bindings": [
                "eb2"
              ],
              "inverted_id": null,
              "is_root": true
            },
            "trials": [],
            "drug_labels": [],
            "source_time": null
          },
          "59de6b3a": {
            "id": "59de6b3a",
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
            "metadata": {
              "edge_bindings": [
                "eb3"
              ],
              "inverted_id": null,
              "is_root": true
            },
            "trials": [],
            "drug_labels": [],
            "source_time": null
          }
        }
      ]
    },
    compress_support_graph_with_no_paths_fails_the_analysis: {
      args: [
        _dead_support_summary_analysis(),
        _dead_support_analysis_paths(),
        dead_support_kgraph(),
        true
      ],
      expected: MissingSupportPathsError
    }
  });

  function __simple_test_case() {
    const _eid_1 = id.gen_eid("eb1", simple_kgraph(), false, true);
    return {
      args: [
        _simple_summary_analysis(),
        _simple_analysis_paths(),
        simple_kgraph()
      ],
      expected: [
        [
          new SummaryPath(["nb1", _eid_1, "nb2"])
        ],
        {
          [_eid_1]: _make_summary_edge(_eid_1, "eb1", true)
        }
      ]
    }
  }

  function __with_support_test_case() {
    const _eid_1 = id.gen_eid("eb1", with_support_kgraph(), false, true);
    const _eid_2 = id.gen_eid("eb2", with_support_kgraph(), false, false);
    const _eid_3 = id.gen_eid("eb3", with_support_kgraph(), false, false);
    const _support_path_1 = new SummaryPath(["nb1", _eid_2, "nb2.1", _eid_3, "nb2"]);
    return {
      args: [
        _with_support_summary_analysis(),
        _with_support_analysis_paths(),
        with_support_kgraph()
      ],
      expected: [
        [
          new SummaryPath(["nb1", _eid_1, "nb2"]),
          _support_path_1
        ],
        {
          [_eid_1]: _make_summary_edge(_eid_1, "eb1", true),
          [_eid_2]: _make_summary_edge(_eid_2, "eb2", false),
          [_eid_3]: _make_summary_edge(_eid_3, "eb3", false)
        }
      ]
    }
  }

  function __dead_support_test_case() {
    return {
      args: [
        _dead_support_summary_analysis(),
        _dead_support_analysis_paths(),
        dead_support_kgraph()
      ],
      expected: MissingSupportPathsError
    }
  }

  async function __with_nested_support_test_case(eid_cache = null) {
    await bl.load_biolink(biolink_config());
    const _eid = [
      id.gen_eid("eb1", with_nested_support_kgraph(), false, true),
      id.gen_eid("eb2", with_nested_support_kgraph(), false, true),
      id.gen_eid("ax1-eb1", with_nested_support_kgraph(), false, false),
      id.gen_eid("ax1-eb2", with_nested_support_kgraph(), false, false),
      id.gen_eid("ax2-eb1", with_nested_support_kgraph(), false, false),
      id.gen_eid("ax3-eb1", with_nested_support_kgraph(), false, false),
      id.gen_eid("ax3-eb2", with_nested_support_kgraph(), false, false),
      id.gen_eid("ax3-eb3", with_nested_support_kgraph(), false, false),
      id.gen_eid("ax4-eb1", with_nested_support_kgraph(), false, false),
      id.gen_eid("ax4-eb2", with_nested_support_kgraph(), false, false)
    ]
    const _inverted_eid = [
      id.gen_eid("eb1", with_nested_support_kgraph(), true, true),
      id.gen_eid("eb2", with_nested_support_kgraph(), true, true),
      id.gen_eid("ax1-eb1", with_nested_support_kgraph(), true, false),
      id.gen_eid("ax1-eb2", with_nested_support_kgraph(), true, false),
      id.gen_eid("ax2-eb1", with_nested_support_kgraph(), true, false),
      id.gen_eid("ax3-eb1", with_nested_support_kgraph(), true, false),
      id.gen_eid("ax3-eb2", with_nested_support_kgraph(), true, false),
      id.gen_eid("ax3-eb3", with_nested_support_kgraph(), true, false),
      id.gen_eid("ax4-eb1", with_nested_support_kgraph(), true, false),
      id.gen_eid("ax4-eb2", with_nested_support_kgraph(), true, false)
    ];
    const _support_path = [
      new SummaryPath(["target", _inverted_eid[3], "nb1", _inverted_eid[2], "answer-1"]),
      new SummaryPath(["target", _inverted_eid[4], "nb1", _inverted_eid[2], "answer-1"]),
      new SummaryPath(["target", _inverted_eid[7], "nb3", _inverted_eid[6], "nb2", _inverted_eid[5], "answer-2"])
    ];
    const _nested_support = new SummaryPath(["nb3", _inverted_eid[9], "nb2.1", _inverted_eid[8], "nb2"]);
    return {
      config_loader: () => bl.load_biolink(biolink_config()),
      args: [
        _with_nested_support_summary_analysis(),
        _with_nested_support_analysis_paths(),
        with_nested_support_kgraph(),
        false,
        eid_cache
      ],
      expected: [
        [
          new SummaryPath(["target", _inverted_eid[0], "answer-1"]),
          new SummaryPath(["target", _inverted_eid[1], "answer-2"]),
          _support_path[0],
          _support_path[1],
          _support_path[2],
          _nested_support
        ],
        {
          [_inverted_eid[0]]: _make_summary_edge(
            _inverted_eid[0],
            "eb1",
            true,
            _eid[0]),
          [_inverted_eid[1]]: _make_summary_edge(_inverted_eid[1], "eb2", true, _eid[1]),
          [_inverted_eid[2]]: _make_summary_edge(_inverted_eid[2], "ax1-eb1", false, _eid[2]),
          [_inverted_eid[3]]: _make_summary_edge(_inverted_eid[3], "ax1-eb2", false, _eid[3]),
          [_inverted_eid[4]]: _make_summary_edge(_inverted_eid[4], "ax2-eb1", false, _eid[4]),
          [_inverted_eid[5]]: _make_summary_edge(_inverted_eid[5], "ax3-eb1", false, _eid[5]),
          [_inverted_eid[6]]: _make_summary_edge(_inverted_eid[6], "ax3-eb2", false, _eid[6]),
          [_inverted_eid[7]]: _make_summary_edge(_inverted_eid[7], "ax3-eb3", false, _eid[7]),
          [_inverted_eid[8]]: _make_summary_edge(_inverted_eid[8], "ax4-eb1", false, _eid[8]),
          [_inverted_eid[9]]: _make_summary_edge(_inverted_eid[9], "ax4-eb2", false, _eid[9])
        }
      ]
    }
  }
}

function _simple_summary_analysis() {
  return test.make_lazy({
    call: analysis_to_summary_analysis,
    args: [
      {
        "edge_bindings": {
          "ab1": { "ids": ["eb1"] }
        }
      },
      simple_kgraph(),
      {}
    ]
  });
}

function _simple_analysis_paths() {
  return test.make_lazy({
    call: gen_analysis_paths,
    args: [
      _simple_summary_analysis(),
      simple_kgraph(),
      "nb1",
      ["nb2"],
      4
    ]
  });
}


function _with_support_summary_analysis() {
  return test.make_lazy({
    call: analysis_to_summary_analysis,
    args: [
      {
        "edge_bindings": {
          "ab1": { "ids": ["eb1"] }
        }
      },
      with_support_kgraph(),
      {
        "ax1": {
          "edges": [
            "eb2",
            "eb3"
          ]
        }
      }
    ],
  });
}

function _with_support_analysis_paths() {
  return test.make_lazy({
    call: gen_analysis_paths,
    args: [
      _with_support_summary_analysis(),
      with_support_kgraph(),
      "nb1",
      ["nb2"],
      4
    ]
  });
}


function _with_nested_support_summary_analysis() {
  return test.make_lazy({
    call: analysis_to_summary_analysis,
    args: [
      {
        "edge_bindings": {
          "ab1": { "ids": ["eb1", "eb2"] }
        }
      },
      with_nested_support_kgraph(),
      {
        "ax1": {
          "edges": [
            "ax1-eb1",
            "ax1-eb2"
          ]
        },
        "ax2": {
          "edges": [
            "ax1-eb1",
            "ax2-eb1"
          ]
        },
        "ax3": {
          "edges": [
            "ax3-eb1",
            "ax3-eb2",
            "ax3-eb3"
          ]
        },
        "ax4": {
          "edges": [
            "ax4-eb1",
            "ax4-eb2"
          ]
        }
      }
    ]
  });
}

function _with_nested_support_analysis_paths() {
  return test.make_lazy({
    call: gen_analysis_paths,
    args: [
      _with_nested_support_summary_analysis(),
      with_nested_support_kgraph(),
      "target",
      ["answer-1", "answer-2"],
      4
    ]
  });
}

function _make_summary_edge(eid, edge_binding, is_root, inverted_id = null) {
  const summary_edge = new SummaryEdge(eid);
  summary_edge.is_root = is_root;
  summary_edge.metadata = {
    edge_bindings: [edge_binding],
    inverted_id: inverted_id,
    is_root: is_root
  }
  return summary_edge;
}

// eb1 (nb1 -> nb2) declares support graph ax1, but ax1 holds only eb2 (nb1 -> nb2.1) and so can
// never reach nb2. gen_analysis_paths visits ax1 and records zero complete paths for it.

function _dead_support_summary_analysis() {
  return test.make_lazy({
    call: analysis_to_summary_analysis,
    args: [
      {
        "edge_bindings": {
          "ab1": { "ids": ["eb1"] }
        }
      },
      dead_support_kgraph(),
      {
        "ax1": {
          "edges": [
            "eb2"
          ]
        }
      }
    ],
  });
}

function _dead_support_analysis_paths() {
  return test.make_lazy({
    call: gen_analysis_paths,
    args: [
      _dead_support_summary_analysis(),
      dead_support_kgraph(),
      "nb1",
      ["nb2"],
      4
    ]
  });
}

function _path_binding_summary_analysis() {
  return test.make_lazy({
    call: analysis_to_summary_analysis,
    args: [
      {
        "path_bindings": {
          "pb1": { "ids": ["ax1"] }
        },
        "score": 0.9
      },
      with_support_kgraph(),
      {
        "ax1": {
          "edges": [
            "eb2",
            "eb3"
          ]
        }
      }
    ]
  });
}

function _path_binding_analysis_paths() {
  return test.make_lazy({
    call: gen_analysis_paths,
    args: [
      _path_binding_summary_analysis(),
      with_support_kgraph(),
      "nb1",
      ["nb2"],
      4
    ]
  });
}
