export { suite }

import * as test from "#test/lib/common.mjs";

const suite = {
  tests: {
    SummaryErrors: _test_SummaryErrors()
  },
  skip: {
    DROPPED: true,
    REASON: true
  }
};

function _test_SummaryErrors() {
  return test.make_class_test({
    "starts-empty": {
      "class_constructor": {
        "args": [true]
      },
      "steps": [
        { "method": "counts", "args": [], "expected": [] },
        { "method": "to_obj", "args": [], "expected": [] }
      ]
    },
    "non-boolean-keep-items-throws": {
      "class_constructor": {
        "args": ["true"],
        "expected": TypeError
      }
    },
    "groups-by-dropped-reason-and-agent": {
      "class_constructor": {
        "args": [true]
      },
      "steps": [
        {
          "method": "record",
          "args": [
            "analysis",
            "support_graph_produced_no_paths",
            "infores:ara1",
            { "result_node": "CHEBI:1", "aux_graph": "ax1", "supported_edge": "eb1" }
          ],
          "expected": undefined
        },
        {
          "method": "record",
          "args": [
            "analysis",
            "support_graph_produced_no_paths",
            "infores:ara1",
            { "result_node": "CHEBI:2", "aux_graph": "ax2", "edge": "eb2" }
          ],
          "expected": undefined
        },
        {
          "method": "record",
          "args": [
            "analysis",
            "support_graph_produced_no_paths",
            "infores:ara2",
            { "result_node": "CHEBI:3", "aux_graph": "ax3", "edge": "eb3" }
          ],
          "expected": undefined
        },
        {
          "method": "record",
          "args": [
            "analysis",
            "edge_not_in_knowledge_graph",
            "infores:ara1",
            { "result_node": "CHEBI:4", "edge": "eb-missing" }
          ],
          "expected": undefined
        },
        {
          "method": "record",
          "args": [
            "edge",
            "edge_has_no_provenance",
            "infores:ara1",
            { "edges": ["eb5", "eb6"] }
          ],
          "expected": undefined
        },
        {
          "method": "to_obj",
          "args": [],
          "expected": [
            {
              "dropped": "analysis",
              "reason": "support_graph_produced_no_paths",
              "agent": "infores:ara1",
              "count": 2,
              "items": [
                { "result_node": "CHEBI:1", "aux_graph": "ax1", "supported_edge": "eb1" },
                { "result_node": "CHEBI:2", "aux_graph": "ax2", "edge": "eb2" }
              ]
            },
            {
              "dropped": "analysis",
              "reason": "support_graph_produced_no_paths",
              "agent": "infores:ara2",
              "count": 1,
              "items": [
                { "result_node": "CHEBI:3", "aux_graph": "ax3", "edge": "eb3" }
              ]
            },
            {
              "dropped": "analysis",
              "reason": "edge_not_in_knowledge_graph",
              "agent": "infores:ara1",
              "count": 1,
              "items": [
                { "result_node": "CHEBI:4", "edge": "eb-missing" }
              ]
            },
            {
              "dropped": "edge",
              "reason": "edge_has_no_provenance",
              "agent": "infores:ara1",
              "count": 1,
              "items": [
                { "edges": ["eb5", "eb6"] }
              ]
            }
          ]
        },
        {
          "method": "counts",
          "args": [],
          "expected": [
            { "dropped": "analysis", "reason": "support_graph_produced_no_paths", "agent": "infores:ara1", "count": 2 },
            { "dropped": "analysis", "reason": "support_graph_produced_no_paths", "agent": "infores:ara2", "count": 1 },
            { "dropped": "analysis", "reason": "edge_not_in_knowledge_graph", "agent": "infores:ara1", "count": 1 },
            { "dropped": "edge", "reason": "edge_has_no_provenance", "agent": "infores:ara1", "count": 1 }
          ]
        }
      ]
    },
    "collapses-identical-items-but-counts-each": {
      "class_constructor": {
        "args": [true]
      },
      "steps": [
        {
          "method": "record",
          "args": ["path", "path_references_dropped_edge", "infores:ara1", { "result_node": "CHEBI:1", "edge": "eb1" }],
          "expected": undefined
        },
        {
          "method": "record",
          "args": ["path", "path_references_dropped_edge", "infores:ara1", { "result_node": "CHEBI:1", "edge": "eb1" }],
          "expected": undefined
        },
        {
          "method": "record",
          "args": ["path", "path_references_dropped_edge", "infores:ara1", { "result_node": "CHEBI:1", "edge": "eb2" }],
          "expected": undefined
        },
        {
          "method": "to_obj",
          "args": [],
          "expected": [
            {
              "dropped": "path",
              "reason": "path_references_dropped_edge",
              "agent": "infores:ara1",
              "count": 3,
              "items": [
                { "result_node": "CHEBI:1", "edge": "eb1" },
                { "result_node": "CHEBI:1", "edge": "eb2" }
              ]
            }
          ]
        }
      ]
    },
    "folds-analysis-edge-records-by-edge": {
      "class_constructor": {
        "args": [true]
      },
      "steps": [
        {
          "method": "record",
          "args": [
            "edge",
            "edge_has_non_biolink_predicate",
            "infores:ara1",
            { "result_index": 0, "analysis_index": 1, "edge": "eb1", "predicate": "biolink:not_a_predicate" }
          ],
          "expected": undefined
        },
        {
          "method": "record",
          "args": [
            "edge",
            "edge_has_non_biolink_predicate",
            "infores:ara1",
            { "result_index": 3, "analysis_index": 0, "edge": "eb1", "predicate": "biolink:not_a_predicate" }
          ],
          "expected": undefined
        },
        {
          "method": "record",
          "args": [
            "edge",
            "edge_has_non_biolink_predicate",
            "infores:ara1",
            { "result_index": 3, "analysis_index": 0, "edge": "eb2", "predicate": "biolink:also_not_a_predicate" }
          ],
          "expected": undefined
        },
        {
          "method": "to_obj",
          "args": [],
          "expected": [
            {
              "dropped": "edge",
              "reason": "edge_has_non_biolink_predicate",
              "agent": "infores:ara1",
              "count": 2,
              "items": [
                {
                  "edge": "eb1",
                  "predicate": "biolink:not_a_predicate",
                  "analyses": [
                    { "result_index": 0, "analysis_index": 1 },
                    { "result_index": 3, "analysis_index": 0 }
                  ]
                },
                {
                  "edge": "eb2",
                  "predicate": "biolink:also_not_a_predicate",
                  "analyses": [
                    { "result_index": 3, "analysis_index": 0 }
                  ]
                }
              ]
            }
          ]
        },
        {
          "method": "counts",
          "args": [],
          "expected": [
            { "dropped": "edge", "reason": "edge_has_non_biolink_predicate", "agent": "infores:ara1", "count": 2 }
          ]
        }
      ]
    },
    "counts-distinct-analysis-edges-without-keeping-items": {
      "class_constructor": {
        "args": []
      },
      "steps": [
        {
          "method": "record",
          "args": [
            "edge",
            "edge_has_non_biolink_predicate",
            "infores:ara1",
            { "result_index": 0, "analysis_index": 1, "edge": "eb1", "predicate": "biolink:not_a_predicate" }
          ],
          "expected": undefined
        },
        {
          "method": "record",
          "args": [
            "edge",
            "edge_has_non_biolink_predicate",
            "infores:ara1",
            { "result_index": 3, "analysis_index": 0, "edge": "eb1", "predicate": "biolink:not_a_predicate" }
          ],
          "expected": undefined
        },
        {
          "method": "counts",
          "args": [],
          "expected": [
            { "dropped": "edge", "reason": "edge_has_non_biolink_predicate", "agent": "infores:ara1", "count": 1 }
          ]
        },
        { "method": "to_obj", "args": [], "expected": [] }
      ]
    },
    "counts-distinct-property-records": {
      "class_constructor": {
        "args": [true]
      },
      "steps": [
        {
          "method": "record",
          "args": ["property", "property_rule_failed", "infores:ara1", { "node": "CHEBI:1", "key": "categories", "message": "no categories" }],
          "expected": undefined
        },
        {
          "method": "record",
          "args": ["property", "property_rule_failed", "infores:ara1", { "node": "CHEBI:1", "key": "categories", "message": "no categories" }],
          "expected": undefined
        },
        {
          "method": "record",
          "args": ["property", "property_rule_failed", "infores:ara1", { "node": "CHEBI:2", "key": "categories", "message": "no categories" }],
          "expected": undefined
        },
        {
          "method": "to_obj",
          "args": [],
          "expected": [
            {
              "dropped": "property",
              "reason": "property_rule_failed",
              "agent": "infores:ara1",
              "count": 2,
              "items": [
                { "node": "CHEBI:1", "key": "categories", "message": "no categories" },
                { "node": "CHEBI:2", "key": "categories", "message": "no categories" }
              ]
            }
          ]
        }
      ]
    },
    "counts-distinct-property-records-without-keeping-items": {
      "class_constructor": {
        "args": []
      },
      "steps": [
        {
          "method": "record",
          "args": ["property", "property_rule_failed", "infores:ara1", { "node": "CHEBI:1", "key": "categories", "message": "no categories" }],
          "expected": undefined
        },
        {
          "method": "record",
          "args": ["property", "property_rule_failed", "infores:ara1", { "node": "CHEBI:1", "key": "categories", "message": "no categories" }],
          "expected": undefined
        },
        {
          "method": "record",
          "args": ["property", "property_rule_failed", "infores:ara1", { "node": "CHEBI:2", "key": "categories", "message": "no categories" }],
          "expected": undefined
        },
        {
          "method": "counts",
          "args": [],
          "expected": [
            { "dropped": "property", "reason": "property_rule_failed", "agent": "infores:ara1", "count": 2 }
          ]
        },
        { "method": "to_obj", "args": [], "expected": [] }
      ]
    },
    "counts-without-keeping-items": {
      "class_constructor": {
        "args": []
      },
      "steps": [
        {
          "method": "record",
          "args": ["result", "result_has_no_paths", "infores:ara1", { "result_node": "CHEBI:1" }],
          "expected": undefined
        },
        {
          "method": "record",
          "args": ["result", "result_has_no_paths", "infores:ara1", { "result_node": "CHEBI:2" }],
          "expected": undefined
        },
        {
          "method": "record",
          "args": ["result", "result_has_no_root_paths", "infores:ara2", { "result_node": "CHEBI:3" }],
          "expected": undefined
        },
        {
          "method": "counts",
          "args": [],
          "expected": [
            { "dropped": "result", "reason": "result_has_no_paths", "agent": "infores:ara1", "count": 2 },
            { "dropped": "result", "reason": "result_has_no_root_paths", "agent": "infores:ara2", "count": 1 }
          ]
        },
        { "method": "to_obj", "args": [], "expected": [] }
      ]
    }
  });
}
