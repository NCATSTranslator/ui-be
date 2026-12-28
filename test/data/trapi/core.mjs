export { suite }

import * as test from "#test/lib/common.mjs";
import {
  load_trapi,
  CONSTANTS,
  _QNode,
  _QEdge,
  _QPath,
  _QGraph,
  MissingPrimarySourceError,
  _MissingKnowledgeGraphError
} from "#lib/trapi/core.mjs";

const suite = {
  tests: {
    client_request_to_trapi_query: _test_client_request_to_trapi_query(),
    set_query_validation: _test_set_query_validation(),
    get_pk: _test_get_pk(),
    has_message: _test_has_message(),
    get_results: _test_get_results(),
    get_auxiliary_graphs: _test_get_auxiliary_graphs(),
    get_auxiliary_graph: _test_get_auxiliary_graph(),
    get_auxiliary_graph_edges: _test_get_auxiliary_graph_edges(),
    get_edge_binding_ids: _test_get_edge_binding_ids(),
    get_node_binding_ids: _test_get_node_binding_ids(),
    get_path_binding_ids: _test_get_path_binding_ids(),
    get_path_binding_edges: _test_get_path_binding_edges(),
    get_analyses: _test_get_analyses(),
    get_resource_id: _test_get_resource_id(),
    get_analysis_score: _test_get_analysis_score(),
    is_pathfinder_analysis: _test_is_pathfinder_analysis(),
    get_ordering_components: _test_get_ordering_components(),
    get_normalized_score: _test_get_normalized_score(),
    get_kgraph: _test_get_kgraph(),
    get_kedge: _test_get_kedge(),
    get_knode: _test_get_knode(),
    has_knode: _test_has_knode(),
    get_attrs: _test_get_attrs(),
    get_attr_id: _test_get_attr_id(),
    get_attr_val: _test_get_attr_val(),
    get_primary_source: _test_get_primary_source(),
    get_subject: _test_get_subject(),
    get_object: _test_get_object(),
    get_predicate: _test_get_predicate(),
    get_missing_kedge_properties: _test_get_missing_kedge_properties(),
    get_support_graphs: _test_get_support_graphs(),
    get_qualifiers: _test_get_qualifiers(),
    get_qualifier_id: _test_get_qualifier_id(),
    get_qualifier_val: _test_get_qualifier_val(),
    get_knowledge_level: _test_get_knowledge_level(),
    get_agent_type: _test_get_agent_type(),
    get_edge_type: _test_get_edge_type(),
    message_to_query_type: _test_message_to_query_type(),
    message_to_endpoints: _test_message_to_endpoints(),
    is_chemical_disease_query: _test_is_chemical_disease_query(),
    is_gene_chemical_query: _test_is_gene_chemical_query(),
    is_pathfinder_query: _test_is_pathfinder_query(),
    is_lookup_query: _test_is_lookup_query(),
    is_valid_query: _test_is_valid_query(),
    AttributeIterator: _test_AttributeIterator(),
    _Query: _test_Query(),
    _QNode: _test_QNode(),
    _QEdge: _test_QEdge(),
    _QPath: _test_QPath(),
    _QGraph: _test_QGraph(),
    _InvalidQualifiersError: _test_InvalidQualifiersError(),
    _MissingQueryGraphError: _test_MissingQueryGraphError(),
    _MissingKnowledgeGraphError: _test_MissingKnowledgeGraphError()
  },
  skip: {
    load_trapi: true,
    AuxGraphNotFoundError: true,
    EdgeBindingNotFoundError: true,
    MissingPrimarySourceError: true,
    CONSTANTS: true
  }
};

function _test_client_request_to_trapi_query() {
  return test.make_function_test({
    "drug--treats-->disease": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "type": "drug",
          "curie": "MONDO:123",
          "direction": null
        }
      ],
      "expected": {
        "message": {
          "query_graph": {
            "nodes": {
              "sn": {
                "categories": ["biolink:ChemicalEntity"]
              },
              "on": {
                "ids": ["MONDO:123"],
                "categories": ["biolink:Disease"]
              }
            },
            "edges": {
              "*": {
                "subject": "sn",
                "object": "on",
                "knowledge_type": "inferred",
                "predicates": ["biolink:treats"]
              }
            }
          }
        }
      }
    },
    "gene--increased_by-->chemical": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "type": "gene",
          "curie": "CHEBI:123",
          "direction": "increased"
        }
      ],
      "expected": {
        "message": {
          "query_graph": {
            "nodes": {
              "sn": {
                "ids": ["CHEBI:123"],
                "categories": ["biolink:ChemicalEntity"]
              },
              "on": {
                "categories": ["biolink:Gene"]
              }
            },
            "edges": {
              "*": {
                "subject": "sn",
                "object": "on",
                "knowledge_type": "inferred",
                "predicates": ["biolink:affects"],
                "constraints": {
                  "qualifiers": [
                    {
                      "biolink:qualified_predicate": "biolink:causes",
                      "biolink:object_aspect_qualifier": "activity_or_abundance",
                      "biolink:object_direction_qualifier": "increased"
                    }
                  ]
                }
              }
            }
          }
        }
      }
    },
    "gene--increased_by-->chemical_trapi_1_6": {
      config_loader: () => load_trapi({
        "query_subject_key": "sn",
        "query_object_key": "on",
        "query_version": "1.6"
      }),
      "args": [
        {
          "type": "gene",
          "curie": "CHEBI:123",
          "direction": "increased"
        }
      ],
      "expected": {
        "message": {
          "query_graph": {
            "nodes": {
              "sn": {
                "ids": ["CHEBI:123"],
                "categories": ["biolink:ChemicalEntity"]
              },
              "on": {
                "categories": ["biolink:Gene"]
              }
            },
            "edges": {
              "*": {
                "subject": "sn",
                "object": "on",
                "knowledge_type": "inferred",
                "predicates": ["biolink:affects"],
                "qualifier_constraints": [
                  {
                    "qualifier_set": [
                      {
                        "qualifier_type_id": "biolink:qualified_predicate",
                        "qualifier_value": "biolink:causes"
                      },
                      {
                        "qualifier_type_id": "biolink:object_aspect_qualifier",
                        "qualifier_value": "activity_or_abundance"
                      },
                      {
                        "qualifier_type_id": "biolink:object_direction_qualifier",
                        "qualifier_value": "increased"
                      }
                    ]
                  }
                ]
              }
            }
          }
        }
      }
    },
    "gene--decreased_by-->chemical": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "type": "gene",
          "curie": "CHEBI:123",
          "direction": "decreased"
        }
      ],
      "expected": {
        "message": {
          "query_graph": {
            "nodes": {
              "sn": {
                "ids": ["CHEBI:123"],
                "categories": ["biolink:ChemicalEntity"]
              },
              "on": {
                "categories": ["biolink:Gene"]
              }
            },
            "edges": {
              "*": {
                "subject": "sn",
                "object": "on",
                "knowledge_type": "inferred",
                "predicates": ["biolink:affects"],
                "constraints": {
                  "qualifiers": [
                    {
                      "biolink:qualified_predicate": "biolink:causes",
                      "biolink:object_aspect_qualifier": "activity_or_abundance",
                      "biolink:object_direction_qualifier": "decreased"
                    }
                  ]
                }
              }
            }
          }
        }
      }
    },
    "chemical--increases-->gene": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "type": "chemical",
          "curie": "NCBIGene:123",
          "direction": "increased"
        }
      ],
      "expected": {
        "message": {
          "query_graph": {
            "nodes": {
              "sn": {
                "categories": ["biolink:ChemicalEntity"]
              },
              "on": {
                "ids": ["NCBIGene:123"],
                "categories": ["biolink:Gene"]
              }
            },
            "edges": {
              "*": {
                "subject": "sn",
                "object": "on",
                "knowledge_type": "inferred",
                "predicates": ["biolink:affects"],
                "constraints": {
                  "qualifiers": [
                    {
                      "biolink:qualified_predicate": "biolink:causes",
                      "biolink:object_aspect_qualifier": "activity_or_abundance",
                      "biolink:object_direction_qualifier": "increased"
                    }
                  ]
                }
              }
            }
          }
        }
      }
    },
    "chemical--decreases-->gene": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "type": "chemical",
          "curie": "NCBIGene:123",
          "direction": "decreased"
        }
      ],
      "expected": {
        "message": {
          "query_graph": {
            "nodes": {
              "sn": {
                "categories": ["biolink:ChemicalEntity"]
              },
              "on": {
                "ids": ["NCBIGene:123"],
                "categories": ["biolink:Gene"]
              }
            },
            "edges": {
              "*": {
                "subject": "sn",
                "object": "on",
                "knowledge_type": "inferred",
                "predicates": ["biolink:affects"],
                "constraints": {
                  "qualifiers": [
                    {
                      "biolink:qualified_predicate": "biolink:causes",
                      "biolink:object_aspect_qualifier": "activity_or_abundance",
                      "biolink:object_direction_qualifier": "decreased"
                    }
                  ]
                }
              }
            }
          }
        }
      }
    },
    "chemicals--related_to-->anything--related_to-->diseases": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "type": "pathfinder",
          "subject": {
            "id": "CHEBI:31690",
            "category": "biolink:ChemicalEntity"
          },
          "object": {
            "id": "MONDO:0004784",
            "category": "biolink:Disease"
          }
        }
      ],
      "expected": {
        "message": {
          "query_graph": {
            "nodes": {
              "sn": {
                "ids": ["CHEBI:31690"],
                "categories": ["biolink:ChemicalEntity"]
              },
              "on": {
                "ids": ["MONDO:0004784"],
                "categories": ["biolink:Disease"]
              }
            },
            "paths": {
              "*0": {
                "subject": "sn",
                "object": "on"
              }
            }
          }
        }
      }
    },
    "chemicals--related_to-->genes--related_to-->diseases": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "type": "pathfinder",
          "subject": {
            "id": "CHEBI:31690",
            "category": "biolink:ChemicalEntity"
          },
          "object": {
            "id": "MONDO:0004784",
            "category": "biolink:Disease"
          },
          "constraint": "biolink:Gene"
        }
      ],
      "expected": {
        "message": {
          "query_graph": {
            "nodes": {
              "sn": {
                "ids": ["CHEBI:31690"],
                "categories": ["biolink:ChemicalEntity"]
              },
              "on": {
                "ids": ["MONDO:0004784"],
                "categories": ["biolink:Disease"]
              }
            },
            "paths": {
              "*0": {
                "subject": "sn",
                "object": "on",
                "constraints": [
                  {
                    "required_intermediate_categories": ["biolink:Gene"]
                  }
                ]
              }
            }
          }
        }
      }
    },
    "chemicals--related_to-->genes--related_to-->diseases_trapi_1_6": {
      config_loader: () => load_trapi({
        "query_subject_key": "sn",
        "query_object_key": "on",
        "query_version": "1.6"
      }),
      "args": [
        {
          "type": "pathfinder",
          "subject": {
            "id": "CHEBI:31690",
            "category": "biolink:ChemicalEntity"
          },
          "object": {
            "id": "MONDO:0004784",
            "category": "biolink:Disease"
          },
          "constraint": "biolink:Gene"
        }
      ],
      "expected": {
        "message": {
          "query_graph": {
            "nodes": {
              "sn": {
                "ids": ["CHEBI:31690"],
                "categories": ["biolink:ChemicalEntity"]
              },
              "on": {
                "ids": ["MONDO:0004784"],
                "categories": ["biolink:Disease"]
              }
            },
            "paths": {
              "*0": {
                "subject": "sn",
                "object": "on",
                "constraints": [
                  {
                    "intermediate_categories": ["biolink:Gene"]
                  }
                ]
              }
            }
          }
        }
      }
    },
    "lookup--related_to-->chemical": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "type": "lookup",
          "subject": {
            "id": "MONDO:123",
            "category": "Disease"
          },
          "object": {
            "category": "ChemicalEntity"
          },
          "node_one_label": "type 2 diabetes mellitus"
        }
      ],
      "expected": {
        "message": {
          "query_graph": {
            "nodes": {
              "sn": {
                "ids": ["MONDO:123"],
                "categories": ["biolink:Disease"]
              },
              "on": {
                "categories": ["biolink:ChemicalEntity"]
              }
            },
            "edges": {
              "*": {
                "subject": "sn",
                "object": "on",
                "knowledge_type": "lookup",
                "predicates": ["biolink:related_to"]
              }
            }
          }
        }
      }
    },
    "lookup_missing_subject": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "type": "lookup",
          "object": {
            "category": "ChemicalEntity"
          },
          "node_one_label": "type 2 diabetes mellitus"
        }
      ],
      "expected": TypeError
    },
    "lookup_missing_subject_id": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "type": "lookup",
          "subject": {
            "category": "Disease"
          },
          "object": {
            "category": "ChemicalEntity"
          },
          "node_one_label": "type 2 diabetes mellitus"
        }
      ],
      "expected": TypeError
    },
    "lookup_missing_subject_category": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "type": "lookup",
          "subject": {
            "id": "MONDO:123"
          },
          "object": {
            "category": "ChemicalEntity"
          },
          "node_one_label": "type 2 diabetes mellitus"
        }
      ],
      "expected": TypeError
    },
    "lookup_missing_object": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "type": "lookup",
          "subject": {
            "id": "MONDO:123",
            "category": "Disease"
          },
          "node_one_label": "type 2 diabetes mellitus"
        }
      ],
      "expected": TypeError
    },
    "lookup_missing_object_category": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "type": "lookup",
          "subject": {
            "id": "MONDO:123",
            "category": "Disease"
          },
          "object": {},
          "node_one_label": "type 2 diabetes mellitus"
        }
      ],
      "expected": TypeError
    }
  });
}

function _test_set_query_validation() {
  return test.make_function_test({
    validation_requested: {
      args: [
        {
          "message": {
            "query_graph": {
              "nodes": {
                "sn": {"categories": ["biolink:ChemicalEntity"]},
                "on": {"ids": ["MONDO:123"], "categories": ["biolink:Disease"]}
              },
              "edges": {
                "e0": {"subject": "sn", "object": "on", "predicates": ["biolink:treats"], "knowledge_type": "inferred"}
              }
            }
          }
        },
        true
      ],
      expected: {
        "message": {
          "query_graph": {
            "nodes": {
              "sn": {"categories": ["biolink:ChemicalEntity"]},
              "on": {"ids": ["MONDO:123"], "categories": ["biolink:Disease"]}
            },
            "edges": {
              "e0": {"subject": "sn", "object": "on", "predicates": ["biolink:treats"], "knowledge_type": "inferred"}
            }
          }
        },
        "validate": true
      }
    },
    validation_not_requested: {
      args: [
        {
          "message": {
            "query_graph": {
              "nodes": {
                "sn": {"categories": ["biolink:ChemicalEntity"]},
                "on": {"ids": ["MONDO:123"], "categories": ["biolink:Disease"]}
              },
              "edges": {
                "e0": {"subject": "sn", "object": "on", "predicates": ["biolink:treats"], "knowledge_type": "inferred"}
              }
            }
          }
        },
        false
      ],
      expected: {
        "message": {
          "query_graph": {
            "nodes": {
              "sn": {"categories": ["biolink:ChemicalEntity"]},
              "on": {"ids": ["MONDO:123"], "categories": ["biolink:Disease"]}
            },
            "edges": {
              "e0": {"subject": "sn", "object": "on", "predicates": ["biolink:treats"], "knowledge_type": "inferred"}
            }
          }
        },
        "validate": false
      }
    },
    replaces_existing_setting: {
      args: [
        {
          "message": {
            "query_graph": {
              "nodes": {
                "sn": {"categories": ["biolink:ChemicalEntity"]},
                "on": {"ids": ["MONDO:123"], "categories": ["biolink:Disease"]}
              },
              "edges": {
                "e0": {"subject": "sn", "object": "on", "predicates": ["biolink:treats"], "knowledge_type": "inferred"}
              }
            }
          },
          "validate": false
        },
        true
      ],
      expected: {
        "message": {
          "query_graph": {
            "nodes": {
              "sn": {"categories": ["biolink:ChemicalEntity"]},
              "on": {"ids": ["MONDO:123"], "categories": ["biolink:Disease"]}
            },
            "edges": {
              "e0": {"subject": "sn", "object": "on", "predicates": ["biolink:treats"], "knowledge_type": "inferred"}
            }
          }
        },
        "validate": true
      }
    }
  });
}

function _test_get_pk() {
  return test.make_function_test({
    valid_message: {
      args: [{"pk": "123"}],
      expected: "123"
    },
    invalid_message: {
      args: [{"ok": "123"}],
      expected: false
    }
  });
}

function _test_has_message() {
  return test.make_function_test({
    response_with_message: {
      args: [
        {
          "logs": [],
          "message": {
            "query_graph": {"nodes": {}, "edges": {}},
            "knowledge_graph": {"nodes": {}, "edges": {}},
            "results": []
          }
        }
      ],
      expected: true
    },
    response_with_empty_message: {
      args: [{"logs": [], "message": {}}],
      expected: true
    },
    response_with_null_message: {
      args: [{"logs": [], "message": null}],
      expected: false
    },
    response_without_message: {
      args: [{"logs": []}],
      expected: false
    },
    empty_placeholder: {
      args: [[]],
      expected: false
    },
    missing_response: {
      args: [null],
      expected: false
    }
  });
}

function _test_get_results() {
  return test.make_function_test({
    "valid_results": {
      "args": [
        {
          "message": {
            "results": [
              {
                "node_bindings": {
                  "on": {
                    "ids": ["NCBIGene:6323"]
                  },
                  "sn": {
                    "ids": ["CHEBI:15420"]
                  }
                },
                "analyses": [
                  {
                    "resource_id": "infores:unsecret-agent",
                    "edge_bindings": {
                      "t_edge": {
                        "ids": ["medik:creative_edge#56", "medik:creative_edge#7"]
                      }
                    },
                    "score": 1,
                    "support_graphs": null,
                    "scoring_method": null,
                    "attributes": null
                  }
                ],
                "ordering_components": {
                  "confidence": 1,
                  "clinical_evidence": 0,
                  "novelty": 0
                },
                "weighted_mean": 0.47619047619047616,
                "sugeno": 1,
                "rank": 2,
                "normalized_score": 100
              }
            ]
          }
        }
      ],
      "expected": [
        {
          "node_bindings": {
            "on": {
              "ids": ["NCBIGene:6323"]
            },
            "sn": {
              "ids": ["CHEBI:15420"]
            }
          },
          "analyses": [
            {
              "resource_id": "infores:unsecret-agent",
              "edge_bindings": {
                "t_edge": {
                  "ids": ["medik:creative_edge#56", "medik:creative_edge#7"]
                }
              },
              "score": 1,
              "support_graphs": null,
              "scoring_method": null,
              "attributes": null
            }
          ],
          "ordering_components": {
            "confidence": 1,
            "clinical_evidence": 0,
            "novelty": 0
          },
          "weighted_mean": 0.47619047619047616,
          "sugeno": 1,
          "rank": 2,
          "normalized_score": 100
        }
      ]
    },
    "no_results": {
      "args": [
        {
          "message": {}
        }
      ],
      "expected": false
    }
  });
}

function _test_get_auxiliary_graphs() {
  return test.make_function_test({
    "valid_aux_graphs": {
      "args": [
        {
          "message": {
            "auxiliary_graphs": {
              "OMNICORP_support_graph_0": {
                "edges": [
                  "b0f3be3d-d0fb-420c-9659-ee04db1a9ec9"
                ],
                "attributes": []
              },
              "OMNICORP_support_graph_1": {
                "edges": [
                  "42937cbf-c2a2-462e-8bb2-f1fc90d6b000"
                ],
                "attributes": []
              },
              "medik:auxiliary_graph#0": {
                "attributes": [],
                "edges": [
                  "medik:edge#1",
                  "medik:edge#2"
                ]
              }
            }
          }
        }
      ],
      "expected": {
        "OMNICORP_support_graph_0": {
          "edges": [
            "b0f3be3d-d0fb-420c-9659-ee04db1a9ec9"
          ],
          "attributes": []
        },
        "OMNICORP_support_graph_1": {
          "edges": [
            "42937cbf-c2a2-462e-8bb2-f1fc90d6b000"
          ],
          "attributes": []
        },
        "medik:auxiliary_graph#0": {
          "attributes": [],
          "edges": [
            "medik:edge#1",
            "medik:edge#2"
          ]
        }
      }
    },
    "empty_aux_graphs": {
      "args": [
        {
          "message": {
            "auxiliary_graphs": {}
          }
        }
      ],
      "expected": {}
    },
    "no_aux_graphs": {
      "args": [
        {
          "message": {}
        }
      ],
      "expected": false
    }
  });
}

function _test_get_auxiliary_graph() {
  return test.make_function_test({
    "valid_aux_graph": {
      "args": [
        "OMNICORP_support_graph_0",
        {
          "OMNICORP_support_graph_0": {
            "edges": [
              "b0f3be3d-d0fb-420c-9659-ee04db1a9ec9"
            ],
            "attributes": []
          }
        }
      ],
      "expected": {
        "edges": [
          "b0f3be3d-d0fb-420c-9659-ee04db1a9ec9"
        ],
        "attributes": []
      }
    },
    "invalid_aux_graph": {
      "args": [
        "OMNICORP_support_graph_1",
        {
          "OMNICORP_support_graph_0": {
            "edges": [
              "b0f3be3d-d0fb-420c-9659-ee04db1a9ec9"
            ],
            "attributes": []
          }
        }
      ],
      "expected": false
    }
  });
}

function _test_get_auxiliary_graph_edges() {
  return test.make_function_test({
    "valid_edges": {
      "args": [
        {
          "edges": [
            "b0f3be3d-d0fb-420c-9659-ee04db1a9ec9"
          ],
          "attributes": []
        }
      ],
      "expected": [
        "b0f3be3d-d0fb-420c-9659-ee04db1a9ec9"
      ]
    },
    "no_edges": {
      "args": [
        {
          "edges": [],
          "attributes": []
        }
      ],
      "expected": []
    },
    "missing_edges": {
      "args": [
        {
          "attributes": []
        }
      ],
      "expected": []
    }
  });
}

function _test_get_edge_binding_ids() {
  return test.make_function_test({
    "valid_edge_bindings": {
      "args": [
        {
          "resource_id": "infores:unsecret-agent",
          "edge_bindings": {
            "t_edge": {
              "ids": ["medik:creative_edge#56", "medik:creative_edge#7"]
            }
          },
          "score": 1,
          "support_graphs": null,
          "scoring_method": null,
          "attributes": null
        }
      ],
      "expected": ["medik:creative_edge#56", "medik:creative_edge#7"]
    },
    "edge_bindings_for_multiple_qedges": {
      "args": [
        {
          "resource_id": "infores:unsecret-agent",
          "edge_bindings": {
            "e0": {
              "ids": ["medik:edge#1"]
            },
            "e1": {
              "ids": ["medik:edge#2", "medik:edge#3"]
            }
          }
        }
      ],
      "expected": ["medik:edge#1", "medik:edge#2", "medik:edge#3"]
    },
    "binding_without_ids": {
      "args": [
        {
          "resource_id": "infores:unsecret-agent",
          "edge_bindings": {
            "t_edge": {}
          }
        }
      ],
      "expected": ReferenceError
    },
    "trapi_1_6_edge_bindings": {
      "args": [
        {
          "resource_id": "infores:unsecret-agent",
          "edge_bindings": {
            "t_edge": [
              {
                "id": "medik:creative_edge#56",
                "attributes": []
              },
              {
                "id": "medik:creative_edge#7",
                "attributes": []
              }
            ]
          }
        }
      ],
      "expected": ["medik:creative_edge#56", "medik:creative_edge#7"]
    },
    "trapi_1_6_edge_bindings_for_multiple_qedges": {
      "args": [
        {
          "resource_id": "infores:unsecret-agent",
          "edge_bindings": {
            "e0": [
              {
                "id": "medik:edge#1",
                "attributes": []
              }
            ],
            "e1": [
              {
                "id": "medik:edge#2",
                "attributes": []
              },
              {
                "id": "medik:edge#3",
                "attributes": []
              }
            ]
          }
        }
      ],
      "expected": ["medik:edge#1", "medik:edge#2", "medik:edge#3"]
    },
    "trapi_1_6_empty_binding_list": {
      "args": [
        {
          "resource_id": "infores:unsecret-agent",
          "edge_bindings": {
            "t_edge": []
          }
        }
      ],
      "expected": []
    },
    "trapi_1_6_binding_without_id": {
      "args": [
        {
          "resource_id": "infores:unsecret-agent",
          "edge_bindings": {
            "t_edge": [
              {
                "attributes": []
              }
            ]
          }
        }
      ],
      "expected": ReferenceError
    },
    "empty_edge_bindings": {
      "args": [
        {
          "resource_id": "infores:unsecret-agent",
          "edge_bindings": {},
          "score": 1,
          "support_graphs": null,
          "scoring_method": null,
          "attributes": null
        }
      ],
      "expected": []
    },
    "missing_edge_bindings": {
      "args": [
        {
          "resource_id": "infores:unsecret-agent",
          "score": 1,
          "support_graphs": null,
          "scoring_method": null,
          "attributes": null
        }
      ],
      "expected": []
    }
  });
}

function _test_get_node_binding_ids() {
  return test.make_function_test({
    "valid_node_bindings": {
      "args": [
        {
          "node_bindings": {
            "on": {
              "ids": ["NCBIGene:6323"]
            },
            "sn": {
              "ids": ["CHEBI:15420"]
            }
          },
          "analyses": [
            {
              "resource_id": "infores:unsecret-agent",
              "edge_bindings": {
                "t_edge": {
                  "ids": ["medik:creative_edge#56", "medik:creative_edge#7"]
                }
              },
              "score": 1,
              "support_graphs": null,
              "scoring_method": null,
              "attributes": null
            }
          ],
          "ordering_components": {
            "confidence": 1,
            "clinical_evidence": 0,
            "novelty": 0
          },
          "weighted_mean": 0.47619047619047616,
          "sugeno": 1,
          "rank": 2,
          "normalized_score": 100
        },
        "sn"
      ],
      "expected": ["CHEBI:15420"]
    },
    "multiple_nodes_bound_to_key": {
      "args": [
        {
          "node_bindings": {
            "on": {
              "ids": ["NCBIGene:6323", "NCBIGene:1017"]
            },
            "sn": {
              "ids": ["CHEBI:15420"]
            }
          }
        },
        "on"
      ],
      "expected": ["NCBIGene:6323", "NCBIGene:1017"]
    },
    "binding_without_ids": {
      "args": [
        {
          "node_bindings": {
            "sn": {}
          }
        },
        "sn"
      ],
      "expected": []
    },
    "ids_not_an_array": {
      "args": [
        {
          "node_bindings": {
            "sn": {
              "ids": "CHEBI:15420"
            }
          }
        },
        "sn"
      ],
      "expected": []
    },
    "trapi_1_6_node_bindings": {
      "args": [
        {
          "node_bindings": {
            "on": [
              {
                "id": "NCBIGene:6323",
                "attributes": []
              }
            ],
            "sn": [
              {
                "id": "CHEBI:15420",
                "attributes": []
              }
            ]
          }
        },
        "sn"
      ],
      "expected": ["CHEBI:15420"]
    },
    "trapi_1_6_multiple_nodes_bound_to_key": {
      "args": [
        {
          "node_bindings": {
            "on": [
              {
                "id": "NCBIGene:6323",
                "attributes": []
              },
              {
                "id": "NCBIGene:1017",
                "query_id": "NCBIGene:6323",
                "attributes": []
              }
            ],
            "sn": [
              {
                "id": "CHEBI:15420",
                "attributes": []
              }
            ]
          }
        },
        "on"
      ],
      "expected": ["NCBIGene:6323", "NCBIGene:1017"]
    },
    "trapi_1_6_empty_binding_list": {
      "args": [
        {
          "node_bindings": {
            "sn": []
          }
        },
        "sn"
      ],
      "expected": []
    },
    "trapi_1_6_binding_without_id": {
      "args": [
        {
          "node_bindings": {
            "sn": [
              {
                "attributes": []
              }
            ]
          }
        },
        "sn"
      ],
      "expected": ReferenceError
    },
    "null_binding": {
      "args": [
        {
          "node_bindings": {
            "sn": null
          }
        },
        "sn"
      ],
      "expected": []
    },
    "no_node_bindings": {
      "args": [
        {
          "node_bindings": {},
          "analyses": [
            {
              "resource_id": "infores:unsecret-agent",
              "edge_bindings": {
                "t_edge": {
                  "ids": ["medik:creative_edge#56", "medik:creative_edge#7"]
                }
              },
              "score": 1,
              "support_graphs": null,
              "scoring_method": null,
              "attributes": null
            }
          ],
          "ordering_components": {
            "confidence": 1,
            "clinical_evidence": 0,
            "novelty": 0
          },
          "weighted_mean": 0.47619047619047616,
          "sugeno": 1,
          "rank": 2,
          "normalized_score": 100
        },
        "sn"
      ],
      "expected": []
    },
    "missing_node_bindings": {
      "args": [
        {
          "analyses": [
            {
              "resource_id": "infores:unsecret-agent",
              "edge_bindings": {
                "t_edge": {
                  "ids": ["medik:creative_edge#56", "medik:creative_edge#7"]
                }
              },
              "score": 1,
              "support_graphs": null,
              "scoring_method": null,
              "attributes": null
            }
          ],
          "ordering_components": {
            "confidence": 1,
            "clinical_evidence": 0,
            "novelty": 0
          },
          "weighted_mean": 0.47619047619047616,
          "sugeno": 1,
          "rank": 2,
          "normalized_score": 100
        },
        "sn"
      ],
      "expected": []
    }
  });
}

function _test_get_path_binding_ids() {
  return test.make_function_test({
    valid_path_bindings: {
      args: [
        {
          resource_id: 'infores:unsecret-agent',
          path_bindings: {
            p0: {ids: ['aux_graph_1']}
          },
          score: 0.9
        }
      ],
      expected: ['aux_graph_1']
    },
    multiple_paths_bound_to_qpath: {
      args: [
        {
          resource_id: 'infores:unsecret-agent',
          path_bindings: {
            p0: {ids: ['aux_graph_1', 'aux_graph_2']}
          }
        }
      ],
      expected: ['aux_graph_1', 'aux_graph_2']
    },
    binding_without_ids: {
      args: [{path_bindings: {p0: {}}}],
      expected: ReferenceError
    },
    trapi_1_6_path_bindings: {
      args: [{path_bindings: {p0: [{id: 'aux_graph_1'}, {id: 'aux_graph_2'}]}}],
      expected: ['aux_graph_1', 'aux_graph_2']
    },
    trapi_1_6_binding_without_id: {
      args: [{path_bindings: {p0: [{}]}}],
      expected: ReferenceError
    },
    empty_path_bindings: {
      args: [{path_bindings: {}}],
      expected: []
    },
    no_path_bindings: {
      args: [{}],
      expected: []
    }
  });
}

function _test_get_path_binding_edges() {
  return test.make_function_test({
    path_bound_to_auxiliary_graph: {
      args: [
        {
          resource_id: 'infores:unsecret-agent',
          path_bindings: {
            p0: {ids: ['aux_graph_1']}
          },
          score: 0.9
        },
        {
          aux_graph_1: {edges: ['edge_1', 'edge_2'], attributes: []},
          aux_graph_2: {edges: ['edge_3'], attributes: []}
        }
      ],
      expected: ['edge_1', 'edge_2']
    },
    only_first_path_binding_is_used: {
      args: [
        {
          path_bindings: {
            p0: {ids: ['aux_graph_2', 'aux_graph_1']}
          }
        },
        {
          aux_graph_1: {edges: ['edge_1', 'edge_2'], attributes: []},
          aux_graph_2: {edges: ['edge_3'], attributes: []}
        }
      ],
      expected: ['edge_3']
    },
    trapi_1_6_path_bound_to_auxiliary_graph: {
      args: [
        {
          resource_id: 'infores:unsecret-agent',
          path_bindings: {
            p0: [{id: 'aux_graph_2'}]
          },
          score: 0.9
        },
        {
          aux_graph_1: {edges: ['edge_1', 'edge_2'], attributes: []},
          aux_graph_2: {edges: ['edge_3'], attributes: []}
        }
      ],
      expected: ['edge_3']
    },
    path_bound_to_unknown_auxiliary_graph: {
      args: [
        {
          path_bindings: {
            p0: {ids: ['aux_graph_9']}
          }
        },
        {
          aux_graph_1: {edges: ['edge_1', 'edge_2'], attributes: []}
        }
      ],
      expected: []
    },
    no_path_bindings: {
      args: [
        {
          edge_bindings: {
            e0: {ids: ['edge_1']}
          }
        },
        {
          aux_graph_1: {edges: ['edge_1', 'edge_2'], attributes: []}
        }
      ],
      expected: []
    }
  });
}

function _test_get_analyses() {
  const analysis_list = [{resource_id: 'infores:unsecret-agent', edge_bindings: {}}];
  return test.make_function_test({
    valid_analyses: {
      args: [{analyses: analysis_list}],
      expected: analysis_list
    },
    empty_analyses: {
      args: [{analyses: []}],
      expected: []
    },
    missing_analyses: {
      args: [{}],
      expected: []
    }
  });
}

function _test_get_resource_id() {
  return test.make_function_test({
    valid_resource_id: {
      args: [{resource_id: 'infores:unsecret-agent'}],
      expected: 'infores:unsecret-agent'
    },
    missing_resource_id: {
      args: [{}],
      expected: false
    }
  });
}

function _test_get_analysis_score() {
  return test.make_function_test({
    valid_score: {
      args: [{score: 0.75}],
      expected: 0.75
    },
    zero_score: {
      args: [{score: 0}],
      expected: 0
    },
    missing_score: {
      args: [{}],
      expected: 0.0
    }
  });
}

function _test_is_pathfinder_analysis() {
  return test.make_function_test({
    path_bindings_only: {
      args: [
        {
          resource_id: 'infores:unsecret-agent',
          path_bindings: {
            p0: {ids: ['aux_graph_1']}
          },
          score: 0.9
        }
      ],
      expected: true
    },
    edge_bindings_only: {
      args: [
        {
          resource_id: 'infores:unsecret-agent',
          edge_bindings: {
            e0: {ids: ['edge_1']}
          },
          score: 0.9
        }
      ],
      expected: false
    },
    edge_and_path_bindings: {
      args: [
        {
          edge_bindings: {
            e0: {ids: ['edge_1']}
          },
          path_bindings: {
            p0: {ids: ['aux_graph_1']}
          }
        }
      ],
      expected: false
    },
    empty_edge_bindings: {
      args: [
        {
          edge_bindings: {},
          path_bindings: {
            p0: {ids: ['aux_graph_1']}
          }
        }
      ],
      expected: true
    },
    trapi_1_6_path_bindings_only: {
      args: [
        {
          resource_id: 'infores:unsecret-agent',
          path_bindings: {
            p0: [{id: 'aux_graph_1'}]
          },
          score: 0.9
        }
      ],
      expected: true
    },
    trapi_1_6_edge_bindings_only: {
      args: [
        {
          resource_id: 'infores:unsecret-agent',
          edge_bindings: {
            e0: [{id: 'edge_1', attributes: []}]
          },
          score: 0.9
        }
      ],
      expected: false
    },
    no_bindings: {
      args: [{resource_id: 'infores:unsecret-agent'}],
      expected: true
    }
  });
}

function _test_get_ordering_components() {
  return test.make_function_test({
    valid_ordering_components: {
      args: [{ordering_components: {confidence: 1, novelty: 0.5, clinical_evidence: 0}}],
      expected: {confidence: 1, novelty: 0.5, clinical_evidence: 0}
    },
    missing_ordering_components: {
      args: [{}],
      expected: {confidence: 0, novelty: 0, clinical_evidence: 0}
    }
  });
}

function _test_get_normalized_score() {
  return test.make_function_test({
    valid_normalized_score: {
      args: [{normalized_score: 100}],
      expected: 100
    },
    missing_normalized_score: {
      args: [{}],
      expected: 0
    }
  });
}

function _test_get_kgraph() {
  return test.make_function_test({
    "valid_kgraph": {
      "args": [
        {
          "message": {
            "knowledge_graph": {
              "nodes": {
                "MONDO:123": {},
                "CHEBI:123": {}
              },
              "edges": {
                "test-edge": {
                  "subject": "CHEBI:123",
                  "object": "MONDO:123",
                  "predicate": "biolink:treats",
                  "attributes": []
                }
              }
            }
          }
        }
      ],
      "expected": {
        "nodes": {
          "MONDO:123": {},
          "CHEBI:123": {}
        },
        "edges": {
          "test-edge": {
            "subject": "CHEBI:123",
            "object": "MONDO:123",
            "predicate": "biolink:treats",
            "attributes": []
          }
        }
      }
    },
    "no_data_response": {
      "args": [
        {
          "message": {
            "results": []
          }
        }
      ],
      "expected": {}
    },
    "query_message": {
      "args": [
        {
          "message": {
            "query_graph": {
              "nodes": {
                "sn": {
                  "categories": ["biolink:ChemicalEntity"]
                },
                "on": {
                  "ids": ["MONDO:123"],
                  "categories": ["biolink:Disease"]
                }
              },
              "edges": {
                "t_edge": {
                  "subject": "sn",
                  "object": "on",
                  "predicates": ["biolink:treats"]
                }
              }
            }
          }
        }
      ],
      "expected": {}
    },
    "results_without_kgraph": {
      "args": [
        {
          "message": {
            "results": [
              {
                "node_bindings": {
                  "sn": {
                    "ids": ["CHEBI:123"]
                  },
                  "on": {
                    "ids": ["MONDO:123"]
                  }
                }
              }
            ]
          }
        }
      ],
      "expected": _MissingKnowledgeGraphError
    }
  });
}

function _test_get_kedge() {
  return test.make_function_test({
    "valid-kedge": {
      "args": [
        "test-edge",
        {
          "nodes": {
            "MONDO:123": {},
            "CHEBI:123": {}
          },
          "edges": {
            "test-edge": {
              "subject": "CHEBI:123",
              "object": "MONDO:123",
              "predicate": "biolink:treats",
              "attributes": []
            }
          }
        }
      ],
      "expected": {
        "subject": "CHEBI:123",
        "object": "MONDO:123",
        "predicate": "biolink:treats",
        "attributes": []
      }
    },
    "invalid-kedge": {
      "args": [
        "test-invalid-edge",
        {
          "nodes": {
            "MONDO:123": {},
            "CHEBI:123": {}
          },
          "edges": {
            "test-edge": {
              "subject": "CHEBI:123",
              "object": "MONDO:123",
              "predicate": "biolink:treats",
              "attributes": []
            }
          }
        }
      ],
      "expected": null
    },
    "missing-kedges": {
      "args": [
        "test-edge",
        {
          "nodes": {
            "MONDO:123": {},
            "CHEBI:123": {}
          }
        }
      ],
      "expected": null
    }
  });
}

function _test_get_knode() {
  return test.make_function_test({
    "valid_knode": {
      "args": [
        "MONDO:123",
        {
          "nodes": {
            "MONDO:123": {},
            "CHEBI:123": {}
          },
          "edges": {
            "test-edge": {
              "subject": "CHEBI:123",
              "object": "MONDO:123",
              "predicate": "biolink:treats",
              "attributes": []
            }
          }
        }
      ],
      "expected": {}
    },
    "invalid_knode": {
      "args": [
        "MONDO:1234",
        {
          "nodes": {
            "MONDO:123": {},
            "CHEBI:123": {}
          },
          "edges": {
            "test-edge": {
              "subject": "CHEBI:123",
              "object": "MONDO:123",
              "predicate": "biolink:treats",
              "attributes": []
            }
          }
        }
      ],
      "expected": null
    },
    "missing-knodes": {
      "args": [
        "MONDO:123",
        {
          "edges": {
            "test-edge": {
              "subject": "CHEBI:123",
              "object": "MONDO:123",
              "predicate": "biolink:treats",
              "attributes": []
            }
          }
        }
      ],
      "expected": null
    }
  });
}

function _test_has_knode() {
  return test.make_function_test({
    "valid_knode": {
      "args": [
        "MONDO:123",
        {
          "nodes": {
            "MONDO:123": {},
            "CHEBI:123": {}
          },
          "edges": {
            "test-edge": {
              "subject": "CHEBI:123",
              "object": "MONDO:123",
              "predicate": "biolink:treats",
              "attributes": []
            }
          }
        }
      ],
      "expected": true
    },
    "invalid_knode": {
      "args": [
        "MONDO:1234",
        {
          "nodes": {
            "MONDO:123": {},
            "CHEBI:123": {}
          },
          "edges": {
            "test-edge": {
              "subject": "CHEBI:123",
              "object": "MONDO:123",
              "predicate": "biolink:treats",
              "attributes": []
            }
          }
        }
      ],
      "expected": false
    },
    "invalid_knode": {
      "args": [
        "MONDO:123",
        {
          "edges": {
            "test-edge": {
              "subject": "CHEBI:123",
              "object": "MONDO:123",
              "predicate": "biolink:treats",
              "attributes": []
            }
          }
        }
      ],
      "expected": false
    }
  });
}

function _test_get_attrs() {
  return test.make_function_test({
    "no_attributes": {
      "args": [
        {
          "attributes": []
        }
      ],
      "expected": []
    },
    "missing_attributes": {
      "args": [
        {}
      ],
      "expected": []
    },
    "valid_attributes": {
      "args": [
        {
          "categories": [
            "biolink:ChemicalEntityOrProteinOrPolypeptide",
            "biolink:NamedThing",
            "biolink:ChemicalEntity",
            "biolink:ChemicalOrDrugOrTreatment",
            "biolink:ChemicalEntityOrGeneOrGeneProduct",
            "biolink:PhysicalEssenceOrOccurrent",
            "biolink:MolecularEntity",
            "biolink:PhysicalEssence",
            "biolink:SmallMolecule"
          ],
          "name": "cangitoxin II",
          "attributes": [
            {
              "attribute_type_id": "biolink:has_count",
              "value": 0,
              "value_type_id": "EDAM:data_0006",
              "original_attribute_name": "omnicorp_article_count"
            },
            {
              "attribute_type_id": "biolink:same_as",
              "value": [
                "GTOPDB:7568"
              ],
              "value_type_id": "linkml:Uriorcurie",
              "original_attribute_name": "equivalent_identifiers"
            },
            {
              "value": 0,
              "value_url": null,
              "attributes": null,
              "description": null,
              "value_type_id": "EDAM:data_0006",
              "attribute_source": null,
              "attribute_type_id": "biolink:has_count",
              "original_attribute_name": "omnicorp_article_count"
            },
            {
              "value": [
                "GTOPDB:7568"
              ],
              "value_url": null,
              "attributes": null,
              "description": null,
              "value_type_id": "linkml:Uriorcurie",
              "attribute_source": null,
              "attribute_type_id": "biolink:same_as",
              "original_attribute_name": "equivalent_identifiers"
            }
          ]
        }
      ],
      "expected": [
        {
          "attribute_type_id": "biolink:has_count",
          "value": 0,
          "value_type_id": "EDAM:data_0006",
          "original_attribute_name": "omnicorp_article_count"
        },
        {
          "attribute_type_id": "biolink:same_as",
          "value": [
            "GTOPDB:7568"
          ],
          "value_type_id": "linkml:Uriorcurie",
          "original_attribute_name": "equivalent_identifiers"
        },
        {
          "value": 0,
          "value_url": null,
          "attributes": null,
          "description": null,
          "value_type_id": "EDAM:data_0006",
          "attribute_source": null,
          "attribute_type_id": "biolink:has_count",
          "original_attribute_name": "omnicorp_article_count"
        },
        {
          "value": [
            "GTOPDB:7568"
          ],
          "value_url": null,
          "attributes": null,
          "description": null,
          "value_type_id": "linkml:Uriorcurie",
          "attribute_source": null,
          "attribute_type_id": "biolink:same_as",
          "original_attribute_name": "equivalent_identifiers"
        }
      ]
    }
  });
}

function _test_get_attr_id() {
  return test.make_function_test({
    "valid_attr_id": {
      "args": [
        {
          "attribute_type_id": "biolink:has_count",
          "value": 0,
          "value_type_id": "EDAM:data_0006",
          "original_attribute_name": "omnicorp_article_count"
        }
      ],
      "expected": "biolink:has_count"
    }
  });
}

function _test_get_attr_val() {
  return test.make_function_test({
    "valid_attr_val": {
      "args": [
        {
          "attribute_type_id": "biolink:has_count",
          "value": 0,
          "value_type_id": "EDAM:data_0006",
          "original_attribute_name": "omnicorp_article_count"
        }
      ],
      "expected": 0
    }
  });
}

function _test_get_primary_source() {
  return test.make_function_test({
    "only_primary_source": {
      "args": [
        {
          "subject": "PUBCHEM.COMPOUND:91666633",
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "knowledge_level": "knowledge_assertion",
          "agent_type": "manual_agent",
          "sources": [
            {
              "resource_id": "infores:gtopdb",
              "resource_role": "primary_knowledge_source",
              "upstream_resource_ids": []
            }
          ],
          "qualifiers": [
            {
              "qualifier_type_id": "biolink:object_direction_qualifier",
              "qualifier_value": "decreased"
            },
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:object_aspect_qualifier",
              "qualifier_value": "activity"
            }
          ],
          "attributes": [
            {
              "attribute_type_id": "biolink:Attribute",
              "value": "pIC50",
              "value_type_id": "EDAM:data_0006",
              "original_attribute_name": "affinity_parameter"
            },
            {
              "attribute_type_id": "aragorn:endogenous",
              "value": false,
              "value_type_id": "xsd:boolean",
              "original_attribute_name": "endogenous"
            },
            {
              "attribute_type_id": "biolink:publications",
              "value": [
                "PMID:29737846"
              ],
              "value_type_id": "linkml:Uriorcurie",
              "original_attribute_name": "publications"
            },
            {
              "attribute_type_id": "biolink:Attribute",
              "value": false,
              "value_type_id": "EDAM:data_0006",
              "original_attribute_name": "primaryTarget"
            },
            {
              "attribute_type_id": "biolink:Attribute",
              "value": 7.349999904632568,
              "value_type_id": "EDAM:data_0006",
              "original_attribute_name": "affinity"
            }
          ]
        }
      ],
      "expected": {
        "infores": "infores:gtopdb",
        "records": []
      }
    },
    "aggregator_sources": {
      "args": [
        {
          "subject": "PUBCHEM.COMPOUND:91666633",
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "knowledge_level": "knowledge_assertion",
          "agent_type": "manual_agent",
          "sources": [
            {
              "resource_id": "infores:automat-gtopdb",
              "resource_role": "aggregator_knowledge_source",
              "upstream_resource_ids": [
                "infores:gtopdb"
              ]
            },
            {
              "resource_id": "infores:gtopdb",
              "resource_role": "primary_knowledge_source",
              "upstream_resource_ids": []
            },
            {
              "resource_id": "infores:automat-robokop",
              "resource_role": "aggregator_knowledge_source",
              "upstream_resource_ids": [
                "infores:gtopdb"
              ]
            },
            {
              "resource_id": "infores:aragorn",
              "resource_role": "aggregator_knowledge_source",
              "upstream_resource_ids": [
                "infores:automat-gtopdb"
              ]
            }
          ],
          "qualifiers": [
            {
              "qualifier_type_id": "biolink:object_direction_qualifier",
              "qualifier_value": "decreased"
            },
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:object_aspect_qualifier",
              "qualifier_value": "activity"
            }
          ],
          "attributes": [
            {
              "attribute_type_id": "biolink:Attribute",
              "value": "pIC50",
              "value_type_id": "EDAM:data_0006",
              "original_attribute_name": "affinity_parameter"
            },
            {
              "attribute_type_id": "aragorn:endogenous",
              "value": false,
              "value_type_id": "xsd:boolean",
              "original_attribute_name": "endogenous"
            },
            {
              "attribute_type_id": "biolink:publications",
              "value": [
                "PMID:29737846"
              ],
              "value_type_id": "linkml:Uriorcurie",
              "original_attribute_name": "publications"
            },
            {
              "attribute_type_id": "biolink:Attribute",
              "value": false,
              "value_type_id": "EDAM:data_0006",
              "original_attribute_name": "primaryTarget"
            },
            {
              "attribute_type_id": "biolink:Attribute",
              "value": 7.349999904632568,
              "value_type_id": "EDAM:data_0006",
              "original_attribute_name": "affinity"
            }
          ]
        }
      ],
      "expected": {
        "infores": "infores:gtopdb",
        "records": []
      }
    },
    "primary_records_take_precedence": {
      "args": [
        {
          "sources": [
            {
              "resource_id": "infores:automat-gtopdb",
              "resource_role": "aggregator_knowledge_source",
              "source_record_urls": [
                "https://automat.renci.org/gtopdb/record/1"
              ]
            },
            {
              "resource_id": "infores:gtopdb",
              "resource_role": "primary_knowledge_source",
              "source_record_urls": [
                "https://www.guidetopharmacology.org/record/1",
                "https://www.guidetopharmacology.org/record/2"
              ]
            }
          ]
        }
      ],
      "expected": {
        "infores": "infores:gtopdb",
        "records": [
          "https://www.guidetopharmacology.org/record/1",
          "https://www.guidetopharmacology.org/record/2"
        ]
      }
    },
    "aggregator_records_fallback": {
      "args": [
        {
          "sources": [
            {
              "resource_id": "infores:aragorn",
              "resource_role": "aggregator_knowledge_source",
              "source_record_urls": []
            },
            {
              "resource_id": "infores:gtopdb",
              "resource_role": "primary_knowledge_source",
              "upstream_resource_ids": []
            },
            {
              "resource_id": "infores:automat-gtopdb",
              "resource_role": "aggregator_knowledge_source",
              "source_record_urls": [
                "https://automat.renci.org/gtopdb/record/2",
                "https://automat.renci.org/gtopdb/record/1"
              ]
            },
            {
              "resource_id": "infores:automat-robokop",
              "resource_role": "aggregator_knowledge_source",
              "source_record_urls": [
                "https://automat.renci.org/robokop/record/1"
              ]
            }
          ]
        }
      ],
      "expected": {
        "infores": "infores:gtopdb",
        "records": [
          "https://automat.renci.org/gtopdb/record/2"
        ]
      }
    },
    "aliased_primary_source": {
      "args": [
        {
          "sources": [
            {
              "resource_id": "infores:geneticskp",
              "resource_role": "primary_knowledge_source"
            },
            {
              "resource_id": "infores:arax",
              "resource_role": "aggregator_knowledge_source",
              "upstream_resource_ids": [
                "infores:geneticskp"
              ]
            },
            {
              "resource_id": "infores:shepherd-arax",
              "resource_role": "aggregator_knowledge_source",
              "upstream_resource_ids": [
                "infores:arax"
              ]
            }
          ]
        }
      ],
      "expected": {
        "infores": "infores:genetics-data-provider",
        "records": []
      }
    },
    "missing_primary_source": {
      "args": [
        {
          "sources": [
            {
              "resource_id": "infores:arax",
              "resource_role": "aggregator_knowledge_source"
            }
          ]
        }
      ],
      "expected": MissingPrimarySourceError
    }
  });
}

function _test_get_subject() {
  return test.make_function_test({
    "valid_subject": {
      "args": [
        {
          "subject": "PUBCHEM.COMPOUND:91666633",
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "knowledge_level": "knowledge_assertion",
          "agent_type": "manual_agent",
          "sources": [
            {
              "resource_id": "infores:automat-gtopdb",
              "resource_role": "aggregator_knowledge_source",
              "upstream_resource_ids": [
                "infores:gtopdb"
              ]
            },
            {
              "resource_id": "infores:gtopdb",
              "resource_role": "primary_knowledge_source",
              "upstream_resource_ids": []
            },
            {
              "resource_id": "infores:automat-robokop",
              "resource_role": "aggregator_knowledge_source",
              "upstream_resource_ids": [
                "infores:gtopdb"
              ]
            },
            {
              "resource_id": "infores:aragorn",
              "resource_role": "aggregator_knowledge_source",
              "upstream_resource_ids": [
                "infores:automat-gtopdb"
              ]
            }
          ],
          "qualifiers": [
            {
              "qualifier_type_id": "biolink:object_direction_qualifier",
              "qualifier_value": "decreased"
            },
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:object_aspect_qualifier",
              "qualifier_value": "activity"
            }
          ],
          "attributes": [
            {
              "attribute_type_id": "biolink:Attribute",
              "value": "pIC50",
              "value_type_id": "EDAM:data_0006",
              "original_attribute_name": "affinity_parameter"
            },
            {
              "attribute_type_id": "aragorn:endogenous",
              "value": false,
              "value_type_id": "xsd:boolean",
              "original_attribute_name": "endogenous"
            },
            {
              "attribute_type_id": "biolink:publications",
              "value": [
                "PMID:29737846"
              ],
              "value_type_id": "linkml:Uriorcurie",
              "original_attribute_name": "publications"
            },
            {
              "attribute_type_id": "biolink:Attribute",
              "value": false,
              "value_type_id": "EDAM:data_0006",
              "original_attribute_name": "primaryTarget"
            },
            {
              "attribute_type_id": "biolink:Attribute",
              "value": 7.349999904632568,
              "value_type_id": "EDAM:data_0006",
              "original_attribute_name": "affinity"
            }
          ]
        }
      ],
      "expected": "PUBCHEM.COMPOUND:91666633"
    }
  });
}

function _test_get_object() {
  return test.make_function_test({
    "valid_object": {
      "args": [
        {
          "subject": "PUBCHEM.COMPOUND:91666633",
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "knowledge_level": "knowledge_assertion",
          "agent_type": "manual_agent",
          "sources": [
            {
              "resource_id": "infores:automat-gtopdb",
              "resource_role": "aggregator_knowledge_source",
              "upstream_resource_ids": [
                "infores:gtopdb"
              ]
            },
            {
              "resource_id": "infores:gtopdb",
              "resource_role": "primary_knowledge_source",
              "upstream_resource_ids": []
            },
            {
              "resource_id": "infores:automat-robokop",
              "resource_role": "aggregator_knowledge_source",
              "upstream_resource_ids": [
                "infores:gtopdb"
              ]
            },
            {
              "resource_id": "infores:aragorn",
              "resource_role": "aggregator_knowledge_source",
              "upstream_resource_ids": [
                "infores:automat-gtopdb"
              ]
            }
          ],
          "qualifiers": [
            {
              "qualifier_type_id": "biolink:object_direction_qualifier",
              "qualifier_value": "decreased"
            },
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:object_aspect_qualifier",
              "qualifier_value": "activity"
            }
          ],
          "attributes": [
            {
              "attribute_type_id": "biolink:Attribute",
              "value": "pIC50",
              "value_type_id": "EDAM:data_0006",
              "original_attribute_name": "affinity_parameter"
            },
            {
              "attribute_type_id": "aragorn:endogenous",
              "value": false,
              "value_type_id": "xsd:boolean",
              "original_attribute_name": "endogenous"
            },
            {
              "attribute_type_id": "biolink:publications",
              "value": [
                "PMID:29737846"
              ],
              "value_type_id": "linkml:Uriorcurie",
              "original_attribute_name": "publications"
            },
            {
              "attribute_type_id": "biolink:Attribute",
              "value": false,
              "value_type_id": "EDAM:data_0006",
              "original_attribute_name": "primaryTarget"
            },
            {
              "attribute_type_id": "biolink:Attribute",
              "value": 7.349999904632568,
              "value_type_id": "EDAM:data_0006",
              "original_attribute_name": "affinity"
            }
          ]
        }
      ],
      "expected": "NCBIGene:6323"
    }
  });
}

function _test_get_predicate() {
  return test.make_function_test({
    predicate_exists: {
      args: [{predicate: "test_predicate"}],
      expected: "test_predicate"
    },
    no_predicate: {
      args: [{}],
      expected: ReferenceError
    }
  });
}

function _test_get_missing_kedge_properties() {
  return test.make_function_test({
    "complete_edge": {
      "args": [{ "subject": "nb1", "predicate": "biolink:treats", "object": "nb2" }],
      "expected": []
    },
    "missing_subject_and_object": {
      "args": [{ "predicate": "biolink:treats" }],
      "expected": ["subject", "object"]
    },
    "null_predicate": {
      "args": [{ "subject": "nb1", "predicate": null, "object": "nb2" }],
      "expected": ["predicate"]
    }
  });
}

function _test_get_support_graphs() {
  return test.make_function_test({
    "valid_support_graphs": {
      "args": [
        {
          "attributes": [
            {
              "attribute_type_id": "biolink:support_graphs",
              "value": [
                "medik:auxiliary_graph#0"
              ]
            }
          ],
          "agent_type": "computational_model",
          "knowledge_level": "prediction",
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "qualifiers": [
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:object_aspect_qualifier",
              "qualifier_value": "activity_or_abundance"
            },
            {
              "qualifier_type_id": "biolink:object_direction_qualifier",
              "qualifier_value": "decreased"
            }
          ],
          "sources": [
            {
              "resource_id": "infores:unsecret-agent",
              "resource_role": "primary_knowledge_source",
              "upstream_resource_ids": []
            }
          ],
          "subject": "CHEBI:6121"
        }
      ],
      "expected": [
        "medik:auxiliary_graph#0"
      ]
    },
    "no_support_graphs": {
      "args": [
        {
          "attributes": [
            {
              "attribute_type_id": "biolink:support_graphs",
              "value": []
            }
          ],
          "agent_type": "computational_model",
          "knowledge_level": "prediction",
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "qualifiers": [
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:object_aspect_qualifier",
              "qualifier_value": "activity_or_abundance"
            },
            {
              "qualifier_type_id": "biolink:object_direction_qualifier",
              "qualifier_value": "decreased"
            }
          ],
          "sources": [
            {
              "resource_id": "infores:unsecret-agent",
              "resource_role": "primary_knowledge_source",
              "upstream_resource_ids": []
            }
          ],
          "subject": "CHEBI:6121"
        }
      ],
      "expected": []
    },
    "missing_support_graphs": {
      "args": [
        {
          "attributes": [],
          "agent_type": "computational_model",
          "knowledge_level": "prediction",
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "qualifiers": [
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:object_aspect_qualifier",
              "qualifier_value": "activity_or_abundance"
            },
            {
              "qualifier_type_id": "biolink:object_direction_qualifier",
              "qualifier_value": "decreased"
            }
          ],
          "sources": [
            {
              "resource_id": "infores:unsecret-agent",
              "resource_role": "primary_knowledge_source",
              "upstream_resource_ids": []
            }
          ],
          "subject": "CHEBI:6121"
        }
      ],
      "expected": []
    }
  });
}

function _test_get_qualifiers() {
  return test.make_function_test({
    "valid_qualifiers": {
      "args": [
        {
          "attributes": [
            {
              "attribute_type_id": "biolink:support_graphs",
              "value": [
                "medik:auxiliary_graph#0"
              ]
            }
          ],
          "agent_type": "computational_model",
          "knowledge_level": "prediction",
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "qualifiers": [
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:object_aspect_qualifier",
              "qualifier_value": "activity_or_abundance"
            },
            {
              "qualifier_type_id": "biolink:object_direction_qualifier",
              "qualifier_value": "decreased"
            }
          ],
          "sources": [
            {
              "resource_id": "infores:unsecret-agent",
              "resource_role": "primary_knowledge_source",
              "upstream_resource_ids": []
            }
          ],
          "subject": "CHEBI:6121"
        }
      ],
      "expected": [
        {
          "qualifier_type_id": "biolink:qualified_predicate",
          "qualifier_value": "biolink:causes"
        },
        {
          "qualifier_type_id": "biolink:qualified_predicate",
          "qualifier_value": "biolink:causes"
        },
        {
          "qualifier_type_id": "biolink:object_aspect_qualifier",
          "qualifier_value": "activity_or_abundance"
        },
        {
          "qualifier_type_id": "biolink:object_direction_qualifier",
          "qualifier_value": "decreased"
        }
      ]
    },
    "no_qualifiers": {
      "args": [
        {
          "attributes": [
            {
              "attribute_type_id": "biolink:support_graphs",
              "value": [
                "medik:auxiliary_graph#0"
              ]
            }
          ],
          "agent_type": "computational_model",
          "knowledge_level": "prediction",
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "qualifiers": [],
          "sources": [
            {
              "resource_id": "infores:unsecret-agent",
              "resource_role": "primary_knowledge_source",
              "upstream_resource_ids": []
            }
          ],
          "subject": "CHEBI:6121"
        }
      ],
      "expected": []
    },
    "missing_qualifiers": {
      "args": [
        {
          "attributes": [
            {
              "attribute_type_id": "biolink:support_graphs",
              "value": [
                "medik:auxiliary_graph#0"
              ]
            }
          ],
          "agent_type": "computational_model",
          "knowledge_level": "prediction",
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "sources": [
            {
              "resource_id": "infores:unsecret-agent",
              "resource_role": "primary_knowledge_source",
              "upstream_resource_ids": []
            }
          ],
          "subject": "CHEBI:6121"
        }
      ],
      "expected": []
    }
  });
}

function _test_get_qualifier_id() {
  return test.make_function_test({
    "valid_qualifier_id": {
      "args": [
        {
          "qualifier_type_id": "biolink:qualified_predicate",
          "qualifier_value": "biolink:causes"
        }
      ],
      "expected": "biolink:qualified_predicate"
    },
    "missing_qualifier_id": {
      "args": [
        {
          "qualifier_value": "biolink:causes"
        }
      ],
      "expected": false
    }
  });
}

function _test_get_qualifier_val() {
  return test.make_function_test({
    "valid_qualifier_id": {
      "args": [
        {
          "qualifier_type_id": "biolink:qualified_predicate",
          "qualifier_value": "biolink:causes"
        }
      ],
      "expected": "biolink:causes"
    }
  });
}

function _test_get_knowledge_level() {
  return test.make_function_test({
    "valid_knowledge_level": {
      "args": [
        {
          "attributes": [
            {
              "attribute_type_id": "biolink:support_graphs",
              "value": [
                "medik:auxiliary_graph#0"
              ]
            }
          ],
          "agent_type": "computational_model",
          "knowledge_level": "prediction",
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "qualifiers": [
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:object_aspect_qualifier",
              "qualifier_value": "activity_or_abundance"
            },
            {
              "qualifier_type_id": "biolink:object_direction_qualifier",
              "qualifier_value": "decreased"
            }
          ],
          "sources": [
            {
              "resource_id": "infores:unsecret-agent",
              "resource_role": "primary_knowledge_source",
              "upstream_resource_ids": []
            }
          ],
          "subject": "CHEBI:6121"
        }
      ],
      "expected": "prediction"
    },
    "missing_knowledge_level": {
      "args": [
        {
          "attributes": [
            {
              "attribute_type_id": "biolink:support_graphs",
              "value": [
                "medik:auxiliary_graph#0"
              ]
            }
          ],
          "agent_type": "computational_model",
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "qualifiers": [
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:object_aspect_qualifier",
              "qualifier_value": "activity_or_abundance"
            },
            {
              "qualifier_type_id": "biolink:object_direction_qualifier",
              "qualifier_value": "decreased"
            }
          ],
          "sources": [
            {
              "resource_id": "infores:unsecret-agent",
              "resource_role": "primary_knowledge_source",
              "upstream_resource_ids": []
            }
          ],
          "subject": "CHEBI:6121"
        }
      ],
      "expected": null
    },
    "trapi_1_6_knowledge_level_attribute": {
      "args": [
        {
          "attributes": [
            {
              "attribute_source": "infores:unsecret-agent",
              "attribute_type_id": "biolink:agent_type",
              "value": "computational_model"
            },
            {
              "attribute_source": "infores:unsecret-agent",
              "attribute_type_id": "biolink:knowledge_level",
              "value": "prediction"
            }
          ],
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "subject": "CHEBI:6121"
        }
      ],
      "expected": "prediction"
    },
    "property_takes_precedence_over_attribute": {
      "args": [
        {
          "attributes": [
            {
              "attribute_source": "infores:unsecret-agent",
              "attribute_type_id": "biolink:knowledge_level",
              "value": "prediction"
            }
          ],
          "knowledge_level": "knowledge_assertion",
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "subject": "CHEBI:6121"
        }
      ],
      "expected": "knowledge_assertion"
    },
    "null_property_falls_back_to_attribute": {
      "args": [
        {
          "attributes": [
            {
              "attribute_source": "infores:unsecret-agent",
              "attribute_type_id": "biolink:knowledge_level",
              "value": "prediction"
            }
          ],
          "knowledge_level": null,
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "subject": "CHEBI:6121"
        }
      ],
      "expected": "prediction"
    }
  });
}

function _test_get_agent_type() {
  return test.make_function_test({
    "valid_agent_type": {
      "args": [
        {
          "attributes": [
            {
              "attribute_type_id": "biolink:support_graphs",
              "value": [
                "medik:auxiliary_graph#0"
              ]
            }
          ],
          "agent_type": "computational_model",
          "knowledge_level": "prediction",
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "qualifiers": [
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:object_aspect_qualifier",
              "qualifier_value": "activity_or_abundance"
            },
            {
              "qualifier_type_id": "biolink:object_direction_qualifier",
              "qualifier_value": "decreased"
            }
          ],
          "sources": [
            {
              "resource_id": "infores:unsecret-agent",
              "resource_role": "primary_knowledge_source",
              "upstream_resource_ids": []
            }
          ],
          "subject": "CHEBI:6121"
        }
      ],
      "expected": "computational_model"
    },
    "missing_agent_type": {
      "args": [
        {
          "attributes": [
            {
              "attribute_type_id": "biolink:support_graphs",
              "value": [
                "medik:auxiliary_graph#0"
              ]
            }
          ],
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "qualifiers": [
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:qualified_predicate",
              "qualifier_value": "biolink:causes"
            },
            {
              "qualifier_type_id": "biolink:object_aspect_qualifier",
              "qualifier_value": "activity_or_abundance"
            },
            {
              "qualifier_type_id": "biolink:object_direction_qualifier",
              "qualifier_value": "decreased"
            }
          ],
          "sources": [
            {
              "resource_id": "infores:unsecret-agent",
              "resource_role": "primary_knowledge_source",
              "upstream_resource_ids": []
            }
          ],
          "subject": "CHEBI:6121"
        }
      ],
      "expected": null
    },
    "trapi_1_6_agent_type_attribute": {
      "args": [
        {
          "attributes": [
            {
              "attribute_source": "infores:unsecret-agent",
              "attribute_type_id": "biolink:knowledge_level",
              "value": "prediction"
            },
            {
              "attribute_source": "infores:unsecret-agent",
              "attribute_type_id": "biolink:agent_type",
              "value": "computational_model"
            }
          ],
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "subject": "CHEBI:6121"
        }
      ],
      "expected": "computational_model"
    },
    "property_takes_precedence_over_attribute": {
      "args": [
        {
          "attributes": [
            {
              "attribute_source": "infores:unsecret-agent",
              "attribute_type_id": "biolink:agent_type",
              "value": "computational_model"
            }
          ],
          "agent_type": "manual_agent",
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "subject": "CHEBI:6121"
        }
      ],
      "expected": "manual_agent"
    },
    "null_property_falls_back_to_attribute": {
      "args": [
        {
          "attributes": [
            {
              "attribute_source": "infores:unsecret-agent",
              "attribute_type_id": "biolink:agent_type",
              "value": "computational_model"
            }
          ],
          "agent_type": null,
          "object": "NCBIGene:6323",
          "predicate": "biolink:affects",
          "subject": "CHEBI:6121"
        }
      ],
      "expected": "computational_model"
    }
  });
}

function _test_get_edge_type() {
  return test.make_function_test({
    direct_edge: {
      args: [{
        attributes: [
          {
            attribute_type_id: "biolink:support_graphs",
            value: []
          }
        ]
      }],
      expected: CONSTANTS.GRAPH.EDGE.TYPE.DIRECT
    },
    indirect_edge: {
      args: [{
        attributes: [
          {
            attribute_type_id: "biolink:support_graphs",
            value: ["test-sgid"]
          }
        ]
      }],
      expected: CONSTANTS.GRAPH.EDGE.TYPE.INDIRECT
    },
    no_support_graphs: {
      args: [{
        attributes: [
          {
            attribute_type_id: "test-attr-id",
            value: "test-attr-val"
          }
        ]
      }],
      expected: CONSTANTS.GRAPH.EDGE.TYPE.DIRECT
    },
    no_attributes: {
      args: [{}],
      expected: CONSTANTS.GRAPH.EDGE.TYPE.DIRECT
    },
  });
}

function _test_message_to_query_type() {
  return test.make_function_test({
    "chemical--affects->gene": {
      "args": [
        {
          "message": {
            "query_graph": {
              "nodes": {
                "sn": {
                  "categories": [
                    "biolink:ChemicalEntity"
                  ],
                  "set_interpretation": "BATCH",
                  "constraints": []
                },
                "on": {
                  "ids": [
                    "NCBIGene:6323"
                  ],
                  "categories": [
                    "biolink:Gene"
                  ],
                  "set_interpretation": "BATCH",
                  "constraints": []
                }
              },
              "edges": {
                "t_edge": {
                  "subject": "sn",
                  "object": "on",
                  "knowledge_type": "inferred",
                  "predicates": [
                    "biolink:affects"
                  ],
                  "constraints": {
                    "qualifiers": [
                      {
                        "biolink:qualified_predicate": "biolink:causes",
                        "biolink:object_aspect_qualifier": "activity_or_abundance",
                        "biolink:object_direction_qualifier": "decreased"
                      }
                    ]
                  }
                }
              }
            }
          }
        }
      ],
      "expected": 0
    },
    "chemical--treats->disease": {
      "args": [
        {
          "message": {
            "query_graph": {
              "nodes": {
                "sn": {
                  "categories": [
                    "biolink:ChemicalEntity"
                  ]
                },
                "on": {
                  "categories": [
                    "biolink:Disease"
                  ],
                  "ids": [
                    "MONDO:0008029"
                  ]
                }
              },
              "edges": {
                "t_edge": {
                  "subject": "sn",
                  "object": "on",
                  "predicates": [
                    "biolink:treats"
                  ],
                  "knowledge_type": "inferred"
                }
              }
            }
          }
        }
      ],
      "expected": 1
    },
    "gene--affected_by->chemical": {
      "args": [
        {
          "message": {
            "query_graph": {
              "nodes": {
                "sn": {
                  "ids": [
                    "PUBCHEM.COMPOUND:4946"
                  ],
                  "categories": [
                    "biolink:ChemicalEntity"
                  ],
                  "is_set": false,
                  "set_interpretation": "BATCH",
                  "set_id": null,
                  "constraints": [],
                  "option_group_id": null
                },
                "on": {
                  "ids": null,
                  "categories": [
                    "biolink:Gene"
                  ],
                  "is_set": false,
                  "set_interpretation": "BATCH",
                  "set_id": null,
                  "constraints": [],
                  "option_group_id": null
                }
              },
              "edges": {
                "t_edge": {
                  "knowledge_type": "inferred",
                  "predicates": [
                    "biolink:affects"
                  ],
                  "subject": "sn",
                  "object": "on",
                  "constraints": {
                    "qualifiers": [
                      {
                        "biolink:qualified_predicate": "biolink:causes",
                        "biolink:object_aspect_qualifier": "activity_or_abundance",
                        "biolink:object_direction_qualifier": "increased"
                      }
                    ]
                  },
                  "exclude": null,
                  "option_group_id": null
                }
              }
            }
          }
        }
      ],
      "expected": 2
    },
    "pathfinder": {
      "args": [
        {
          "message": {
            "query_graph": {
              "nodes": {
                "sn": {
                  "ids": [
                    "CHEBI:5931"
                  ],
                  "categories": [
                    "biolink:ChemicalEntity"
                  ]
                },
                "on": {
                  "ids": [
                    "MONDO:0005015"
                  ],
                  "categories": [
                    "biolink:Disease"
                  ]
                }
              },
              "paths": {
                "p0": {
                  "subject": "sn",
                  "object": "on"
                }
              }
            }
          }
        }
      ],
      "expected": 3
    },
    "lookup_over_creative_category_pair": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "message": {
            "query_graph": {
              "nodes": {
                "sn": {
                  "ids": ["MONDO:123"],
                  "categories": ["biolink:Disease"]
                },
                "on": {
                  "categories": ["biolink:ChemicalEntity"]
                }
              },
              "edges": {
                "e0": {
                  "subject": "sn",
                  "object": "on",
                  "knowledge_type": "lookup",
                  "predicates": ["biolink:related_to"]
                }
              }
            }
          }
        }
      ],
      "expected": 4
    },
    "lookup_over_unsupported_category_pair": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "message": {
            "query_graph": {
              "nodes": {
                "sn": {
                  "ids": ["MONDO:123"],
                  "categories": ["biolink:Disease"]
                },
                "on": {
                  "categories": ["biolink:Disease"]
                }
              },
              "edges": {
                "e0": {
                  "subject": "sn",
                  "object": "on",
                  "knowledge_type": "lookup",
                  "predicates": ["biolink:related_to"]
                }
              }
            }
          }
        }
      ],
      "expected": 4
    },
    "omitted_knowledge_type_defaults_to_lookup": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "message": {
            "query_graph": {
              "nodes": {
                "sn": {
                  "categories": ["biolink:ChemicalEntity"]
                },
                "on": {
                  "ids": ["NCBIGene:6323"],
                  "categories": ["biolink:Gene"]
                }
              },
              "edges": {
                "e0": {
                  "subject": "sn",
                  "object": "on",
                  "predicates": ["biolink:affects"]
                }
              }
            }
          }
        }
      ],
      "expected": 4
    }
  });
}

function _test_message_to_endpoints() {
  return test.make_function_test({
    "chemical--affects->gene": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "message": {
            "query_graph": {
              "nodes": {
                "sn": {
                  "categories": [
                    "biolink:ChemicalEntity"
                  ],
                  "set_interpretation": "BATCH",
                  "constraints": []
                },
                "on": {
                  "ids": [
                    "NCBIGene:6323"
                  ],
                  "categories": [
                    "biolink:Gene"
                  ],
                  "set_interpretation": "BATCH",
                  "constraints": []
                }
              },
              "edges": {
                "t_edge": {
                  "subject": "sn",
                  "object": "on",
                  "knowledge_type": "inferred",
                  "predicates": [
                    "biolink:affects"
                  ],
                  "constraints": {
                    "qualifiers": [
                      {
                        "biolink:qualified_predicate": "biolink:causes",
                        "biolink:object_aspect_qualifier": "activity_or_abundance",
                        "biolink:object_direction_qualifier": "decreased"
                      }
                    ]
                  }
                }
              }
            }
          }
        }
      ],
      "expected": ["sn", "on"]
    },
    "chemical--treats->disease": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "message": {
            "query_graph": {
              "nodes": {
                "sn": {
                  "categories": [
                    "biolink:ChemicalEntity"
                  ]
                },
                "on": {
                  "categories": [
                    "biolink:Disease"
                  ],
                  "ids": [
                    "MONDO:0008029"
                  ]
                }
              },
              "edges": {
                "t_edge": {
                  "subject": "sn",
                  "object": "on",
                  "predicates": [
                    "biolink:treats"
                  ],
                  "knowledge_type": "inferred"
                }
              }
            }
          }
        }
      ],
      "expected": ["sn", "on"]
    },
    "gene--affected_by->chemical": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "message": {
            "query_graph": {
              "nodes": {
                "sn": {
                  "ids": [
                    "PUBCHEM.COMPOUND:4946"
                  ],
                  "categories": [
                    "biolink:ChemicalEntity"
                  ],
                  "is_set": false,
                  "set_interpretation": "BATCH",
                  "set_id": null,
                  "constraints": [],
                  "option_group_id": null
                },
                "on": {
                  "ids": null,
                  "categories": [
                    "biolink:Gene"
                  ],
                  "is_set": false,
                  "set_interpretation": "BATCH",
                  "set_id": null,
                  "constraints": [],
                  "option_group_id": null
                }
              },
              "edges": {
                "t_edge": {
                  "knowledge_type": "inferred",
                  "predicates": [
                    "biolink:affects"
                  ],
                  "subject": "sn",
                  "object": "on",
                  "constraints": {
                    "qualifiers": [
                      {
                        "biolink:qualified_predicate": "biolink:causes",
                        "biolink:object_aspect_qualifier": "activity_or_abundance",
                        "biolink:object_direction_qualifier": "increased"
                      }
                    ]
                  },
                  "exclude": null,
                  "option_group_id": null
                }
              }
            }
          }
        }
      ],
      "expected": ["on", "sn"]
    },
    "pathfinder": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "message": {
            "query_graph": {
              "nodes": {
                "sn": {
                  "ids": [
                    "CHEBI:5931"
                  ],
                  "categories": [
                    "biolink:SmallMolecule",
                    "biolink:ChemicalEntity"
                  ]
                },
                "on": {
                  "ids": [
                    "MONDO:0005015"
                  ],
                  "categories": [
                    "biolink:Disease"
                  ]
                }
              },
              "paths": {
                "p0": {
                  "subject": "sn",
                  "object": "on"
                }
              }
            }
          }
        }
      ],
      "expected": ["sn", "on"]
    },
    "lookup": {
      config_loader: () => load_trapi(_test_config),
      "args": [
        {
          "message": {
            "query_graph": {
              "nodes": {
                "sn": {
                  "ids": ["MONDO:123"],
                  "categories": ["biolink:Disease"]
                },
                "on": {
                  "categories": ["biolink:ChemicalEntity"]
                }
              },
              "edges": {
                "e0": {
                  "subject": "sn",
                  "object": "on",
                  "knowledge_type": "lookup",
                  "predicates": ["biolink:related_to"]
                }
              }
            }
          }
        }
      ],
      "expected": ["on", "sn"]
    }
  });
}

function _test_is_chemical_disease_query() {
  return test.make_function_test({
    "chemical--affects->gene": {
      "args": [
        0
      ],
      "expected": false
    },
    "chemical--treats->disease": {
      "args": [
        1
      ],
      "expected": true
    },
    "gene--affected_by->chemical": {
      "args": [
        2
      ],
      "expected": false
    },
    "pathfinder": {
      "args": [
        3
      ],
      "expected": false
    }
  });
}

function _test_is_gene_chemical_query() {
  return test.make_function_test({
    "chemical--affects->gene": {
      "args": [
        0
      ],
      "expected": false
    },
    "chemical--treats->disease": {
      "args": [
        1
      ],
      "expected": false
    },
    "gene--affected_by->chemical": {
      "args": [
        2
      ],
      "expected": true
    },
    "pathfinder": {
      "args": [
        3
      ],
      "expected": false
    }
  });
}

function _test_is_pathfinder_query() {
  return test.make_function_test({
    "chemical--affects->gene": {
      "args": [
        0
      ],
      "expected": false
    },
    "chemical--treats->disease": {
      "args": [
        1
      ],
      "expected": false
    },
    "gene--affected_by->chemical": {
      "args": [
        2
      ],
      "expected": false
    },
    "pathfinder": {
      "args": [
        3
      ],
      "expected": true
    }
  });
}

function _test_is_lookup_query() {
  return test.make_function_test({
    "chemical--affects->gene": {
      "args": [
        0
      ],
      "expected": false
    },
    "chemical--treats->disease": {
      "args": [
        1
      ],
      "expected": false
    },
    "gene--affected_by->chemical": {
      "args": [
        2
      ],
      "expected": false
    },
    "pathfinder": {
      "args": [
        3
      ],
      "expected": false
    },
    "lookup": {
      "args": [
        4
      ],
      "expected": true
    }
  });
}

function _test_is_valid_query() {
  return test.make_function_test({
    "chemical--affects->gene": {
      "args": [
        0
      ],
      "expected": true
    },
    "chemical--treats->disease": {
      "args": [
        1
      ],
      "expected": true
    },
    "gene--affected_by->chemical": {
      "args": [
        2
      ],
      "expected": true
    },
    "pathfinder": {
      "args": [
        3
      ],
      "expected": true
    },
    "lookup": {
      "args": [
        4
      ],
      "expected": true
    },
    "invalid_template": {
      "args": [
        9999
      ],
      "expected": false
    }
  });
}

function _test_AttributeIterator() {
  return test.make_class_test({
    "empty_class_constructor": {
      "class_constructor": {
        "args": []
      },
      "steps": [
        {
          "method": "has_next",
          "args": [],
          "expected": false
        },
        {
          "method": "next",
          "args": [],
          "expected": RangeError
        },
        {
          "method": "find_one",
          "args": [
            ["test_attr_id"]
          ],
          "expected": null
        },
        {
          "method": "find_all",
          "args": [
            ["test_attr_id"]
          ],
          "expected": []
        }
      ]
    },
    "no_attributes": {
      "class_constructor": {
        "args": [[]]
      },
      "steps": [
        {
          "method": "has_next",
          "args": [],
          "expected": false
        },
        {
          "method": "next",
          "args": [],
          "expected": RangeError
        },
        {
          "method": "find_one",
          "args": [
            ["test_attr_id"]
          ],
          "expected": null
        },
        {
          "method": "find_all",
          "args": [
            ["test_attr_id"]
          ],
          "expected": []
        },
      ]
    },
    "finding_single_attributes": {
      "class_constructor": {
        "args": [
          {
            "attributes": [
              {
                "attribute_type_id": "biolink:has_count",
                "value": 0,
                "value_type_id": "EDAM:data_0006",
                "original_attribute_name": "omnicorp_article_count"
              },
              {
                "attribute_type_id": "biolink:same_as",
                "value": [
                  "GTOPDB:7568"
                ],
                "value_type_id": "linkml:Uriorcurie",
                "original_attribute_name": "equivalent_identifiers"
              },
              {
                "value": 0,
                "value_url": null,
                "attributes": null,
                "description": null,
                "value_type_id": "EDAM:data_0006",
                "attribute_source": null,
                "attribute_type_id": "biolink:has_count",
                "original_attribute_name": "omnicorp_article_count"
              },
              {
                "value": [
                  "GTOPDB:7568"
                ],
                "value_url": null,
                "attributes": null,
                "description": null,
                "value_type_id": "linkml:Uriorcurie",
                "attribute_source": null,
                "attribute_type_id": "biolink:same_as",
                "original_attribute_name": "equivalent_identifiers"
              }
            ]
          }
        ]
      },
      "steps": [
        {
          "method": "has_next",
          "args": [],
          "expected": true
        },
        {
          "method": "find_one",
          "args": [
            ["biolink:same_as"]
          ],
          "expected": {
            "attribute_type_id": "biolink:same_as",
            "value": [
              "GTOPDB:7568"
            ],
            "value_type_id": "linkml:Uriorcurie",
            "original_attribute_name": "equivalent_identifiers"
          }
        },
        {
          "method": "has_next",
          "args": [],
          "expected": true
        },
        {
          "method": "find_one",
          "args": [
            ["biolink:has_count"]
          ],
          "expected": {
            "value": 0,
            "value_url": null,
            "attributes": null,
            "description": null,
            "value_type_id": "EDAM:data_0006",
            "attribute_source": null,
            "attribute_type_id": "biolink:has_count",
            "original_attribute_name": "omnicorp_article_count"
          }
        },
        {
          "method": "has_next",
          "args": [],
          "expected": true
        },
        {
          "method": "find_one",
          "args": [
            ["biolink:has_count"]
          ],
          "expected": null
        },
        {
          "method": "has_next",
          "args": [],
          "expected": false
        }
      ]
    },
    "finding_all_attributes": {
      "class_constructor": {
        "args": [
          {
            "attributes": [
              {
                "attribute_type_id": "biolink:has_count",
                "value": 0,
                "value_type_id": "EDAM:data_0006",
                "original_attribute_name": "omnicorp_article_count"
              },
              {
                "attribute_type_id": "biolink:same_as",
                "value": [
                  "GTOPDB:7568"
                ],
                "value_type_id": "linkml:Uriorcurie",
                "original_attribute_name": "equivalent_identifiers"
              },
              {
                "value": 0,
                "value_url": null,
                "attributes": null,
                "description": null,
                "value_type_id": "EDAM:data_0006",
                "attribute_source": null,
                "attribute_type_id": "biolink:has_count",
                "original_attribute_name": "omnicorp_article_count"
              },
              {
                "value": [
                  "GTOPDB:7568"
                ],
                "value_url": null,
                "attributes": null,
                "description": null,
                "value_type_id": "linkml:Uriorcurie",
                "attribute_source": null,
                "attribute_type_id": "biolink:same_as",
                "original_attribute_name": "equivalent_identifiers"
              }
            ]
          }
        ]
      },
      "steps": [
        {
          "method": "find_all",
          "args": [
            ["biolink:same_as"]
          ],
          "expected": [
            {
              "attribute_type_id": "biolink:same_as",
              "value": [
                "GTOPDB:7568"
              ],
              "value_type_id": "linkml:Uriorcurie",
              "original_attribute_name": "equivalent_identifiers"
            },
            {
              "value": [
                "GTOPDB:7568"
              ],
              "value_url": null,
              "attributes": null,
              "description": null,
              "value_type_id": "linkml:Uriorcurie",
              "attribute_source": null,
              "attribute_type_id": "biolink:same_as",
              "original_attribute_name": "equivalent_identifiers"
            }
          ]
        },
        {
          "method": "has_next",
          "args": [],
          "expected": false
        }
      ]
    },
  });
}

const _test_config = {
  "query_subject_key": "sn",
  "query_object_key":  "on",
  "query_version": "2.0"
};

function _test_Query() {
  return test.make_class_test({
    "drug_request": {
      "class_constructor": {
        "args": [
          {
            "type": "drug",
            "curie": "MONDO:123",
            "direction": null
          }
        ],
        "expected": {
          "type": CONSTANTS.QGRAPH.TEMPLATE.CHEMICAL_DISEASE,
          "curie": "MONDO:123",
          "direction": null,
          "subject": null,
          "object": null,
          "constraint": null
        }
      }
    },
    "gene_request": {
      "class_constructor": {
        "args": [
          {
            "type": "gene",
            "curie": "CHEBI:123",
            "direction": "increased"
          }
        ],
        "expected": {
          "type": CONSTANTS.QGRAPH.TEMPLATE.GENE_CHEMICAL,
          "curie": "CHEBI:123",
          "direction": "increased",
          "subject": null,
          "object": null,
          "constraint": null
        }
      }
    },
    "chemical_request": {
      "class_constructor": {
        "args": [
          {
            "type": "chemical",
            "curie": "NCBIGene:123",
            "direction": "decreased"
          }
        ],
        "expected": {
          "type": CONSTANTS.QGRAPH.TEMPLATE.CHEMICAL_GENE,
          "curie": "NCBIGene:123",
          "direction": "decreased",
          "subject": null,
          "object": null,
          "constraint": null
        }
      }
    },
    "pathfinder_request": {
      "class_constructor": {
        "args": [
          {
            "type": "pathfinder",
            "subject": { "id": "MONDO:123", "category": "Disease" },
            "object": { "id": "CHEBI:123", "category": "ChemicalEntity" },
            "constraint": "biolink:Gene"
          }
        ],
        "expected": {
          "type": CONSTANTS.QGRAPH.TEMPLATE.PATHFINDER,
          "curie": null,
          "direction": null,
          "subject": { "id": "MONDO:123", "category": "Disease" },
          "object": { "id": "CHEBI:123", "category": "ChemicalEntity" },
          "constraint": "biolink:Gene"
        }
      }
    },
    "lookup_request": {
      "class_constructor": {
        "args": [
          {
            "type": "lookup",
            "subject": { "id": "MONDO:123", "category": "Disease" },
            "object": { "category": "ChemicalEntity" }
          }
        ],
        "expected": {
          "type": CONSTANTS.QGRAPH.TEMPLATE.LOOKUP,
          "curie": null,
          "direction": null,
          "subject": { "id": "MONDO:123", "category": "Disease" },
          "object": { "category": "ChemicalEntity" },
          "constraint": null
        }
      }
    },
    "request_not_an_object": {
      "class_constructor": {
        "args": [null],
        "expected": TypeError
      }
    },
    "request_is_an_array": {
      "class_constructor": {
        "args": [["drug"]],
        "expected": TypeError
      }
    },
    "unknown_type": {
      "class_constructor": {
        "args": [{ "type": "protein", "curie": "UniProtKB:P12345" }],
        "expected": RangeError
      }
    },
    "missing_type": {
      "class_constructor": {
        "args": [{ "curie": "MONDO:123" }],
        "expected": RangeError
      }
    }
  });
}

function _test_QNode() {
  return test.make_class_test({
    "with_curies": {
      "class_constructor": {
        "args": ["on", "Disease", ["MONDO:123"]],
        "expected": _expected_qnode_on_disease()
      },
      "steps": [
        {
          "method": "to_trapi",
          "args": [],
          "expected": {
            "ids": ["MONDO:123"],
            "categories": ["biolink:Disease"]
          }
        },
        {
          "get": "binding",
          "expected": "on"
        }
      ]
    },
    "without_curies": {
      "class_constructor": {
        "args": ["sn", "ChemicalEntity"],
        "expected": _expected_qnode_sn_chemical()
      },
      "steps": [
        {
          "method": "to_trapi",
          "args": [],
          "expected": {
            "categories": ["biolink:ChemicalEntity"]
          }
        }
      ]
    },
    "empty_curies": {
      "class_constructor": {
        "args": ["sn", "ChemicalEntity", []],
        "expected": _expected_qnode_sn_chemical()
      },
      "steps": [
        {
          "method": "to_trapi",
          "args": [],
          "expected": {
            "categories": ["biolink:ChemicalEntity"]
          }
        }
      ]
    },
    "pretagged_category": {
      "class_constructor": {
        "args": ["sn", "biolink:ChemicalEntity"],
        "expected": _expected_qnode_sn_chemical()
      }
    },
    "missing_category": {
      "class_constructor": {
        "args": ["sn"],
        "expected": TypeError
      }
    },
    "null_category": {
      "class_constructor": {
        "args": ["sn", null, ["MONDO:123"]],
        "expected": TypeError
      }
    },
    "from_trapi": {
      "steps": [
        {
          "method": "from_trapi",
          "args": [
            "on",
            {
              "ids": ["MONDO:123"],
              "categories": ["biolink:Disease"]
            }
          ],
          "expected": _expected_qnode_on_disease()
        },
        {
          "method": "from_trapi",
          "args": [
            "sn",
            {
              "categories": ["biolink:ChemicalEntity"]
            }
          ],
          "expected": _expected_qnode_sn_chemical()
        },
        {
          "method": "from_trapi",
          "args": [
            "sn",
            {
              "ids": ["CHEBI:123"]
            }
          ],
          "expected": ReferenceError
        }
      ]
    }
  });
}

function _test_QEdge() {
  return test.make_class_test({
    "inferred_without_constraints": {
      "class_constructor": {
        "args": [_qnode_sn_chemical(), _qnode_on_disease(), "treats"],
        "expected": {
          "subject": _expected_qnode_sn_chemical(),
          "object": _expected_qnode_on_disease(),
          "predicates": ["biolink:treats"],
          "query_mode": "inferred"
        }
      },
      "steps": [
        {
          "method": "to_trapi",
          "args": [],
          "expected": {
            "subject": "sn",
            "object": "on",
            "predicates": ["biolink:treats"],
            "knowledge_type": "inferred"
          }
        },
        {
          "method": "get_constraints",
          "args": [],
          "expected": undefined
        },
        {
          "method": "gen_binding",
          "args": [],
          "expected": "539ce0db"
        }
      ]
    },
    "pretagged_predicate": {
      "class_constructor": {
        "args": [_qnode_sn_chemical(), _qnode_on_disease(), "biolink:treats"],
        "expected": {
          "subject": _expected_qnode_sn_chemical(),
          "object": _expected_qnode_on_disease(),
          "predicates": ["biolink:treats"],
          "query_mode": "inferred"
        }
      },
      "steps": [
        {
          "method": "gen_binding",
          "args": [],
          "expected": "539ce0db"
        }
      ]
    },
    "lookup_mode": {
      "class_constructor": {
        "args": [_qnode_sn_disease(), _qnode_on_chemical(), "related_to", null, "lookup"],
        "expected": {
          "subject": _expected_qnode_sn_disease(),
          "object": _expected_qnode_on_chemical(),
          "predicates": ["biolink:related_to"],
          "query_mode": "lookup"
        }
      },
      "steps": [
        {
          "method": "to_trapi",
          "args": [],
          "expected": {
            "subject": "sn",
            "object": "on",
            "predicates": ["biolink:related_to"],
            "knowledge_type": "lookup"
          }
        },
        {
          "method": "gen_binding",
          "args": [],
          "expected": "701bc289"
        }
      ]
    },
    "empty_constraints": {
      "class_constructor": {
        "args": [_qnode_sn_chemical(), _qnode_on_gene(), "affects", []],
        "expected": {
          "subject": _expected_qnode_sn_chemical(),
          "object": _expected_qnode_on_gene(),
          "predicates": ["biolink:affects"],
          "query_mode": "inferred"
        }
      },
      "steps": [
        {
          "method": "get_constraints",
          "args": [],
          "expected": undefined
        }
      ]
    },
    "with_constraints": {
      "config_loader": () => load_trapi(_test_config),
      "class_constructor": {
        "args": [_qnode_sn_chemical(), _qnode_on_gene(), "affects", [_qualifier_set_increased()]],
        "expected": {
          "subject": _expected_qnode_sn_chemical(),
          "object": _expected_qnode_on_gene(),
          "predicates": ["biolink:affects"],
          "query_mode": "inferred",
          "qualifier_constraints": [_qualifier_set_increased()]
        }
      },
      "steps": [
        {
          "method": "to_trapi",
          "args": [],
          "expected": {
            "subject": "sn",
            "object": "on",
            "predicates": ["biolink:affects"],
            "constraints": {
              "qualifiers": [
                {
                  "biolink:qualified_predicate": "biolink:causes",
                  "biolink:object_aspect_qualifier": "activity_or_abundance",
                  "biolink:object_direction_qualifier": "increased"
                }
              ]
            },
            "knowledge_type": "inferred"
          }
        },
        {
          "method": "get_constraints",
          "args": [],
          "expected": [_qualifier_set_increased()]
        }
      ]
    },
    "with_constraints_trapi_1_6": {
      "config_loader": () => load_trapi({
        "query_subject_key": "sn",
        "query_object_key": "on",
        "query_version": "1.6"
      }),
      "class_constructor": {
        "args": [
          { "binding": "sn", "categories": ["biolink:ChemicalEntity"] },
          { "binding": "on", "ids": ["NCBIGene:123"], "categories": ["biolink:Gene"] },
          "affects",
          [
            {
              "biolink:qualified_predicate": "biolink:causes",
              "biolink:object_aspect_qualifier": "activity_or_abundance",
              "biolink:object_direction_qualifier": "increased"
            }
          ]
        ]
      },
      "steps": [
        {
          "method": "to_trapi",
          "args": [],
          "expected": {
            "subject": "sn",
            "object": "on",
            "predicates": ["biolink:affects"],
            "qualifier_constraints": [
              {
                "qualifier_set": [
                  {
                    "qualifier_type_id": "biolink:qualified_predicate",
                    "qualifier_value": "biolink:causes"
                  },
                  {
                    "qualifier_type_id": "biolink:object_aspect_qualifier",
                    "qualifier_value": "activity_or_abundance"
                  },
                  {
                    "qualifier_type_id": "biolink:object_direction_qualifier",
                    "qualifier_value": "increased"
                  }
                ]
              }
            ],
            "knowledge_type": "inferred"
          }
        }
      ]
    },
    "set_constraints_after_construction": {
      "config_loader": () => load_trapi(_test_config),
      "class_constructor": {
        "args": [_qnode_sn_chemical(), _qnode_on_gene(), "affects"]
      },
      "steps": [
        {
          "method": "get_constraints",
          "args": [],
          "expected": undefined
        },
        {
          "method": "set_constraints",
          "args": [[_qualifier_set_increased()]],
          "expected": [_qualifier_set_increased()]
        },
        {
          "method": "to_trapi",
          "args": [],
          "expected": {
            "subject": "sn",
            "object": "on",
            "predicates": ["biolink:affects"],
            "constraints": {
              "qualifiers": [
                {
                  "biolink:qualified_predicate": "biolink:causes",
                  "biolink:object_aspect_qualifier": "activity_or_abundance",
                  "biolink:object_direction_qualifier": "increased"
                }
              ]
            },
            "knowledge_type": "inferred"
          }
        }
      ]
    },
    "from_trapi": {
      "steps": [
        {
          "method": "from_trapi",
          "args": [
            {
              "subject": "sn",
              "object": "on",
              "predicates": ["biolink:treats"],
              "knowledge_type": "inferred"
            },
            { "sn": _qnode_sn_chemical(), "on": _qnode_on_disease() }
          ],
          "expected": {
            "subject": _expected_qnode_sn_chemical(),
            "object": _expected_qnode_on_disease(),
            "predicates": ["biolink:treats"],
            "query_mode": "inferred"
          }
        },
        {
          "method": "from_trapi",
          "args": [
            {
              "subject": "sn",
              "object": "on",
              "predicates": ["biolink:related_to"]
            },
            { "sn": _qnode_sn_disease(), "on": _qnode_on_chemical() }
          ],
          "expected": {
            "subject": _expected_qnode_sn_disease(),
            "object": _expected_qnode_on_chemical(),
            "predicates": ["biolink:related_to"],
            "query_mode": "lookup"
          }
        },
        {
          "method": "from_trapi",
          "args": [
            {
              "subject": "sn",
              "object": "on",
              "predicates": ["biolink:affects"],
              "constraints": {
                "qualifiers": [
                  {
                    "biolink:qualified_predicate": "biolink:causes",
                    "biolink:object_aspect_qualifier": "activity_or_abundance",
                    "biolink:object_direction_qualifier": "increased"
                  }
                ]
              },
              "knowledge_type": "inferred"
            },
            { "sn": _qnode_sn_chemical(), "on": _qnode_on_gene() }
          ],
          "expected": {
            "subject": _expected_qnode_sn_chemical(),
            "object": _expected_qnode_on_gene(),
            "predicates": ["biolink:affects"],
            "query_mode": "inferred",
            "qualifier_constraints": [_qualifier_set_increased()]
          }
        },
        {
          "method": "from_trapi",
          "args": [
            {
              "subject": "sn",
              "object": "on",
              "predicates": ["biolink:treats"],
              "constraints": {
                "knowledge_level": { "behavior": "ALLOW", "values": ["knowledge_assertion"] }
              }
            },
            { "sn": _qnode_sn_chemical(), "on": _qnode_on_disease() }
          ],
          "expected": {
            "subject": _expected_qnode_sn_chemical(),
            "object": _expected_qnode_on_disease(),
            "predicates": ["biolink:treats"],
            "query_mode": "lookup"
          }
        },
        {
          "method": "from_trapi",
          "args": [
            {
              "subject": "sn",
              "object": "on",
              "predicates": ["biolink:affects"],
              "qualifier_constraints": [
                {
                  "qualifier_set": [
                    { "qualifier_type_id": "biolink:qualified_predicate", "qualifier_value": "biolink:causes" },
                    { "qualifier_type_id": "biolink:object_aspect_qualifier", "qualifier_value": "activity_or_abundance" },
                    { "qualifier_type_id": "biolink:object_direction_qualifier", "qualifier_value": "increased" }
                  ]
                }
              ],
              "knowledge_type": "inferred"
            },
            { "sn": _qnode_sn_chemical(), "on": _qnode_on_gene() }
          ],
          "expected": {
            "subject": _expected_qnode_sn_chemical(),
            "object": _expected_qnode_on_gene(),
            "predicates": ["biolink:affects"],
            "query_mode": "inferred",
            "qualifier_constraints": [
              {
                "biolink:qualified_predicate": "biolink:causes",
                "biolink:object_aspect_qualifier": "activity_or_abundance",
                "biolink:object_direction_qualifier": "increased"
              }
            ]
          }
        },
        {
          "method": "from_trapi",
          "args": [
            {
              "subject": "sn",
              "object": "on",
              "predicates": ["biolink:treats"],
              "attribute_constraints": [],
              "exclude": null,
              "knowledge_type": "inferred",
              "option_group_id": null,
              "qualifier_constraints": []
            },
            { "sn": _qnode_sn_chemical(), "on": _qnode_on_disease() }
          ],
          "expected": {
            "subject": _expected_qnode_sn_chemical(),
            "object": _expected_qnode_on_disease(),
            "predicates": ["biolink:treats"],
            "query_mode": "inferred"
          }
        },
        {
          "method": "from_trapi",
          "args": [
            {
              "subject": "sn",
              "object": "on",
              "predicates": ["biolink:affects"],
              "qualifier_constraints": [
                { "attribute_set": [] }
              ]
            },
            { "sn": _qnode_sn_chemical(), "on": _qnode_on_gene() }
          ],
          "expected": ReferenceError
        },
        {
          "method": "from_trapi",
          "args": [
            {
              "subject": "sn",
              "object": "on"
            },
            { "sn": _qnode_sn_chemical(), "on": _qnode_on_disease() }
          ],
          "expected": ReferenceError
        }
      ]
    },
    "round_trip_without_constraints": {
      "steps": [
        {
          "method": "from_trapi",
          "args": [
            new _QEdge(_qnode_sn_chemical(), _qnode_on_disease(), "treats").to_trapi(),
            { "sn": _qnode_sn_chemical(), "on": _qnode_on_disease() }
          ],
          "expected": {
            "subject": _expected_qnode_sn_chemical(),
            "object": _expected_qnode_on_disease(),
            "predicates": ["biolink:treats"],
            "query_mode": "inferred"
          }
        }
      ]
    },
    "round_trip_with_constraints": {
      "steps": [
        {
          "method": "from_trapi",
          "args": [
            new _QEdge(_qnode_sn_chemical(), _qnode_on_gene(), "affects", [_qualifier_set_increased()]).to_trapi(),
            { "sn": _qnode_sn_chemical(), "on": _qnode_on_gene() }
          ],
          "expected": {
            "subject": _expected_qnode_sn_chemical(),
            "object": _expected_qnode_on_gene(),
            "predicates": ["biolink:affects"],
            "query_mode": "inferred",
            "qualifier_constraints": [_qualifier_set_increased()]
          }
        }
      ]
    }
  });
}

function _test_QPath() {
  return test.make_class_test({
    "with_constraint": {
      "config_loader": () => load_trapi(_test_config),
      "class_constructor": {
        "args": ["p0", "sn", "on", "biolink:Gene"],
        "expected": {
          "binding": "p0",
          "subject": "sn",
          "object": "on",
          "constraint": "biolink:Gene"
        }
      },
      "steps": [
        {
          "method": "to_trapi",
          "args": [],
          "expected": {
            "subject": "sn",
            "object": "on",
            "constraints": [{ "required_intermediate_categories": ["biolink:Gene"] }]
          }
        }
      ]
    },
    "with_constraint_trapi_1_6": {
      "config_loader": () => load_trapi({
        "query_subject_key": "sn",
        "query_object_key": "on",
        "query_version": "1.6"
      }),
      "class_constructor": {
        "args": ["p0", "sn", "on", "biolink:Gene"]
      },
      "steps": [
        {
          "method": "to_trapi",
          "args": [],
          "expected": {
            "subject": "sn",
            "object": "on",
            "constraints": [{ "intermediate_categories": ["biolink:Gene"] }]
          }
        }
      ]
    },
    "without_constraint": {
      "class_constructor": {
        "args": ["p0", "sn", "on", null],
        "expected": {
          "binding": "p0",
          "subject": "sn",
          "object": "on",
          "constraint": null
        }
      },
      "steps": [
        {
          "method": "to_trapi",
          "args": [],
          "expected": {
            "subject": "sn",
            "object": "on"
          }
        }
      ]
    },
    "gen_binding": {
      "steps": [
        {
          "method": "gen_binding",
          "args": [],
          "expected": "p0"
        }
      ]
    },
    "from_trapi": {
      "steps": [
        {
          "method": "from_trapi",
          "args": ["p0", { "subject": "sn", "object": "on" }],
          "expected": {
            "binding": "p0",
            "subject": "sn",
            "object": "on",
            "constraint": null
          }
        },
        {
          "method": "from_trapi",
          "args": [
            "p0",
            {
              "subject": "sn",
              "object": "on",
              "constraints": [{ "required_intermediate_categories": ["biolink:Gene"] }]
            }
          ],
          "expected": {
            "binding": "p0",
            "subject": "sn",
            "object": "on",
            "constraint": "biolink:Gene"
          }
        },
        {
          "method": "from_trapi",
          "args": [
            "p0",
            {
              "subject": "sn",
              "object": "on",
              "constraints": [{ "intermediate_categories": ["biolink:Gene"] }]
            }
          ],
          "expected": {
            "binding": "p0",
            "subject": "sn",
            "object": "on",
            "constraint": "biolink:Gene"
          }
        },
        {
          "method": "from_trapi",
          "args": [
            "p0",
            {
              "subject": "sn",
              "object": "on",
              "constraints": [
                {
                  "intermediate_categories": ["biolink:Gene"],
                  "required_intermediate_categories": ["biolink:Disease"]
                }
              ]
            }
          ],
          "expected": {
            "binding": "p0",
            "subject": "sn",
            "object": "on",
            "constraint": "biolink:Disease"
          }
        },
        {
          "method": "from_trapi",
          "args": ["p0", { "subject": "sn" }],
          "expected": ReferenceError
        }
      ]
    },
    "round_trip_without_constraint": {
      "steps": [
        {
          "method": "from_trapi",
          "args": ["p0", new _QPath("p0", "sn", "on", null).to_trapi()],
          "expected": {
            "binding": "p0",
            "subject": "sn",
            "object": "on",
            "constraint": null
          }
        }
      ]
    },
    "round_trip_with_constraint": {
      "steps": [
        {
          "method": "from_trapi",
          "args": ["p0", new _QPath("p0", "sn", "on", "biolink:Gene").to_trapi()],
          "expected": {
            "binding": "p0",
            "subject": "sn",
            "object": "on",
            "constraint": "biolink:Gene"
          }
        }
      ]
    }
  });
}

function _test_QGraph() {
  return test.make_class_test({
    "default_constructor": {
      "class_constructor": {
        "args": [],
        "expected": {
          "qnodes": {},
          "qconnections": {},
          "_query_type": "standard"
        }
      },
      "steps": [
        {
          "method": "to_trapi",
          "args": [],
          "expected": {
            "nodes": {},
            "edges": {}
          }
        }
      ]
    },
    "chemical_disease": {
      "config_loader": () => load_trapi(_test_config),
      "class_constructor": {
        "args": [
          { "sn": _qnode_sn_chemical(), "on": _qnode_on_disease() },
          { "e0": new _QEdge(_qnode_sn_chemical(), _qnode_on_disease(), "treats") }
        ],
        "expected": {
          "qnodes": {
            "sn": _expected_qnode_sn_chemical(),
            "on": _expected_qnode_on_disease()
          },
          "qconnections": {
            "e0": {
              "subject": _expected_qnode_sn_chemical(),
              "object": _expected_qnode_on_disease(),
              "predicates": ["biolink:treats"],
              "query_mode": "inferred"
            }
          },
          "_query_type": "standard"
        }
      },
      "steps": [
        {
          "method": "to_trapi",
          "args": [],
          "expected": {
            "nodes": {
              "sn": { "categories": ["biolink:ChemicalEntity"] },
              "on": { "ids": ["MONDO:123"], "categories": ["biolink:Disease"] }
            },
            "edges": {
              "e0": {
                "subject": "sn",
                "object": "on",
                "predicates": ["biolink:treats"],
                "knowledge_type": "inferred"
              }
            }
          }
        },
        {
          "method": "get_type",
          "args": [],
          "expected": CONSTANTS.QGRAPH.TEMPLATE.CHEMICAL_DISEASE
        },
        {
          "method": "_is_lookup",
          "args": [],
          "expected": false
        }
      ]
    },
    "gene_chemical": {
      "config_loader": () => load_trapi(_test_config),
      "class_constructor": {
        "args": [
          { "sn": _qnode_sn_chemical_with_id(), "on": _qnode_on_gene_without_id() },
          { "e0": new _QEdge(_qnode_sn_chemical_with_id(), _qnode_on_gene_without_id(), "affects", [_qualifier_set_increased()]) }
        ]
      },
      "steps": [
        {
          "method": "get_type",
          "args": [],
          "expected": CONSTANTS.QGRAPH.TEMPLATE.GENE_CHEMICAL
        }
      ]
    },
    "chemical_gene": {
      "config_loader": () => load_trapi(_test_config),
      "class_constructor": {
        "args": [
          { "sn": _qnode_sn_chemical(), "on": _qnode_on_gene() },
          { "e0": new _QEdge(_qnode_sn_chemical(), _qnode_on_gene(), "affects", [_qualifier_set_increased()]) }
        ]
      },
      "steps": [
        {
          "method": "get_type",
          "args": [],
          "expected": CONSTANTS.QGRAPH.TEMPLATE.CHEMICAL_GENE
        }
      ]
    },
    "lookup": {
      "config_loader": () => load_trapi(_test_config),
      "class_constructor": {
        "args": [
          { "sn": _qnode_sn_disease(), "on": _qnode_on_chemical() },
          { "e0": new _QEdge(_qnode_sn_disease(), _qnode_on_chemical(), "related_to", null, "lookup") }
        ]
      },
      "steps": [
        {
          "method": "_is_lookup",
          "args": [],
          "expected": true
        },
        {
          "method": "get_type",
          "args": [],
          "expected": CONSTANTS.QGRAPH.TEMPLATE.LOOKUP
        },
        {
          "method": "to_trapi",
          "args": [],
          "expected": {
            "nodes": {
              "sn": { "ids": ["MONDO:123"], "categories": ["biolink:Disease"] },
              "on": { "categories": ["biolink:ChemicalEntity"] }
            },
            "edges": {
              "e0": {
                "subject": "sn",
                "object": "on",
                "predicates": ["biolink:related_to"],
                "knowledge_type": "lookup"
              }
            }
          }
        }
      ]
    },
    "pathfinder": {
      "config_loader": () => load_trapi(_test_config),
      "class_constructor": {
        "args": [
          { "sn": _qnode_sn_disease(), "on": _qnode_on_chemical_with_id() },
          { "p0": new _QPath("p0", "sn", "on", "biolink:Gene") },
          "pathfinder"
        ],
        "expected": {
          "qnodes": {
            "sn": _expected_qnode_sn_disease(),
            "on": _expected_qnode_on_chemical_with_id()
          },
          "qconnections": {
            "p0": {
              "binding": "p0",
              "subject": "sn",
              "object": "on",
              "constraint": "biolink:Gene"
            }
          },
          "_query_type": "pathfinder"
        }
      },
      "steps": [
        {
          "method": "to_trapi",
          "args": [],
          "expected": {
            "nodes": {
              "sn": { "ids": ["MONDO:123"], "categories": ["biolink:Disease"] },
              "on": { "ids": ["CHEBI:123"], "categories": ["biolink:ChemicalEntity"] }
            },
            "paths": {
              "p0": {
                "subject": "sn",
                "object": "on",
                "constraints": [{ "required_intermediate_categories": ["biolink:Gene"] }]
              }
            }
          }
        },
        {
          "method": "get_type",
          "args": [],
          "expected": CONSTANTS.QGRAPH.TEMPLATE.PATHFINDER
        }
      ]
    },
    "unsupported_query_type": {
      "class_constructor": {
        "args": [{}, {}, "bogus"]
      },
      "steps": [
        {
          "method": "to_trapi",
          "args": [],
          "expected": Error
        }
      ]
    },
    "unsupported_template": {
      "config_loader": () => load_trapi(_test_config),
      "class_constructor": {
        "args": [
          { "sn": new _QNode("sn", "Disease"), "on": _qnode_on_gene() },
          { "e0": new _QEdge(new _QNode("sn", "Disease"), _qnode_on_gene(), "related_to") }
        ]
      },
      "steps": [
        {
          "method": "get_type",
          "args": [],
          "expected": RangeError
        }
      ]
    },
    "from_trapi": {
      "steps": [
        {
          "method": "from_trapi",
          "args": [
            {
              "nodes": {
                "sn": { "categories": ["biolink:ChemicalEntity"] },
                "on": { "ids": ["MONDO:123"], "categories": ["biolink:Disease"] }
              },
              "edges": {
                "e0": {
                  "subject": "sn",
                  "object": "on",
                  "predicates": ["biolink:treats"],
                  "knowledge_type": "inferred"
                }
              }
            }
          ],
          "expected": {
            "qnodes": {
              "sn": _expected_qnode_sn_chemical(),
              "on": _expected_qnode_on_disease()
            },
            "qconnections": {
              "e0": {
                "subject": _expected_qnode_sn_chemical(),
                "object": _expected_qnode_on_disease(),
                "predicates": ["biolink:treats"],
                "query_mode": "inferred"
              }
            },
            "_query_type": "standard"
          }
        },
        {
          "method": "from_trapi",
          "args": [
            {
              "nodes": {
                "sn": { "ids": ["MONDO:123"], "categories": ["biolink:Disease"] },
                "on": { "ids": ["CHEBI:123"], "categories": ["biolink:ChemicalEntity"] }
              },
              "paths": {
                "p0": { "subject": "sn", "object": "on" }
              }
            }
          ],
          "expected": {
            "qnodes": {
              "sn": _expected_qnode_sn_disease(),
              "on": _expected_qnode_on_chemical_with_id()
            },
            "qconnections": {
              "p0": {
                "binding": "p0",
                "subject": "sn",
                "object": "on",
                "constraint": null
              }
            },
            "_query_type": "pathfinder"
          }
        },
        {
          "method": "from_trapi",
          "args": [
            {
              "nodes": {
                "sn": { "categories": ["biolink:ChemicalEntity"] },
                "on": { "ids": ["MONDO:123"], "categories": ["biolink:Disease"] }
              },
              "edges": {},
              "paths": {}
            }
          ],
          "expected": Error
        },
        {
          "method": "from_trapi",
          "args": [
            {
              "nodes": {
                "sn": { "categories": ["biolink:ChemicalEntity"] },
                "on": { "ids": ["MONDO:123"], "categories": ["biolink:Disease"] }
              }
            }
          ],
          "expected": Error
        },
        {
          "method": "from_trapi",
          "args": [
            {
              "edges": {}
            }
          ],
          "expected": ReferenceError
        }
      ]
    },
    "round_trip_gene_chemical": {
      "steps": [
        {
          "method": "from_trapi",
          "args": [
            new _QGraph(
              { "sn": _qnode_sn_chemical_with_id(), "on": _qnode_on_gene_without_id() },
              { "e0": new _QEdge(_qnode_sn_chemical_with_id(), _qnode_on_gene_without_id(), "affects", [_qualifier_set_increased()]) }
            ).to_trapi()
          ],
          "expected": {
            "qnodes": {
              "sn": { "ids": ["CHEBI:123"], "categories": ["biolink:ChemicalEntity"], "binding": "sn" },
              "on": { "categories": ["biolink:Gene"], "binding": "on" }
            },
            "qconnections": {
              "e0": {
                "subject": { "ids": ["CHEBI:123"], "categories": ["biolink:ChemicalEntity"], "binding": "sn" },
                "object": { "categories": ["biolink:Gene"], "binding": "on" },
                "predicates": ["biolink:affects"],
                "query_mode": "inferred",
                "qualifier_constraints": [_qualifier_set_increased()]
              }
            },
            "_query_type": "standard"
          }
        }
      ]
    },
    "round_trip_pathfinder": {
      "steps": [
        {
          "method": "from_trapi",
          "args": [
            new _QGraph(
              { "sn": _qnode_sn_disease(), "on": _qnode_on_chemical_with_id() },
              { "p0": new _QPath("p0", "sn", "on", "biolink:Gene") },
              "pathfinder"
            ).to_trapi()
          ],
          "expected": {
            "qnodes": {
              "sn": _expected_qnode_sn_disease(),
              "on": _expected_qnode_on_chemical_with_id()
            },
            "qconnections": {
              "p0": {
                "binding": "p0",
                "subject": "sn",
                "object": "on",
                "constraint": "biolink:Gene"
              }
            },
            "_query_type": "pathfinder"
          }
        }
      ]
    }
  });
}

function _test_InvalidQualifiersError() {
  return test.make_class_test({
    "message_includes_edge": {
      "class_constructor": {
        "args": [{ "subject": "CHEBI:123", "object": "MONDO:123", "qualifiers": "bad" }]
      },
      "steps": [
        {
          "get": "message",
          "expected": 'Invalid qualifiers in knowledge edge: {"subject":"CHEBI:123","object":"MONDO:123","qualifiers":"bad"}'
        }
      ]
    }
  });
}

function _test_MissingQueryGraphError() {
  return test.make_class_test({
    "message_includes_message": {
      "class_constructor": {
        "args": [{ "message": { "knowledge_graph": {} } }]
      },
      "steps": [
        {
          "get": "message",
          "expected": 'No query graph in {"message":{"knowledge_graph":{}}}'
        }
      ]
    }
  });
}

function _test_MissingKnowledgeGraphError() {
  return test.make_class_test({
    "message_states_the_problem": {
      "class_constructor": {
        "args": []
      },
      "steps": [
        {
          "get": "message",
          "expected": "Message has results but no knowledge graph"
        }
      ]
    }
  });
}

function _qnode_sn_chemical() {
  return new _QNode("sn", "ChemicalEntity");
}

function _expected_qnode_sn_chemical() {
  return { "categories": ["biolink:ChemicalEntity"], "binding": "sn" };
}

function _qnode_sn_chemical_with_id() {
  return new _QNode("sn", "ChemicalEntity", ["CHEBI:123"]);
}

function _qnode_on_chemical() {
  return new _QNode("on", "ChemicalEntity");
}

function _expected_qnode_on_chemical() {
  return { "categories": ["biolink:ChemicalEntity"], "binding": "on" };
}

function _qnode_on_chemical_with_id() {
  return new _QNode("on", "ChemicalEntity", ["CHEBI:123"]);
}

function _expected_qnode_on_chemical_with_id() {
  return { "ids": ["CHEBI:123"], "categories": ["biolink:ChemicalEntity"], "binding": "on" };
}

function _qnode_on_disease() {
  return new _QNode("on", "Disease", ["MONDO:123"]);
}

function _expected_qnode_on_disease() {
  return { "ids": ["MONDO:123"], "categories": ["biolink:Disease"], "binding": "on" };
}

function _qnode_sn_disease() {
  return new _QNode("sn", "Disease", ["MONDO:123"]);
}

function _expected_qnode_sn_disease() {
  return { "ids": ["MONDO:123"], "categories": ["biolink:Disease"], "binding": "sn" };
}

function _qnode_on_gene() {
  return new _QNode("on", "Gene", ["NCBIGene:123"]);
}

function _expected_qnode_on_gene() {
  return { "ids": ["NCBIGene:123"], "categories": ["biolink:Gene"], "binding": "on" };
}

function _qnode_on_gene_without_id() {
  return new _QNode("on", "Gene");
}

function _qualifier_set_increased() {
  return {
    "biolink:qualified_predicate": "biolink:causes",
    "biolink:object_aspect_qualifier": "activity_or_abundance",
    "biolink:object_direction_qualifier": "increased"
  };
}
