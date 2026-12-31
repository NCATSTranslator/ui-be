export { suite }

import * as test from "#test/lib/common.mjs";
import * as bl from "#lib/biolink-model.mjs";
import * as taglib from "#lib/taglib.mjs";
import { SummaryEdge } from "#lib/summarization/SummaryEdge.mjs";
import { SummaryErrors } from "#lib/summarization/SummaryErrors.mjs";
import { biolink_config } from "#test/data/summarization/kgraphs.mjs";

await bl.load_biolink(biolink_config());

const suite = {
  tests: {
    finalize_edges: _test_finalize_edges(),
    _filter_redundant_provenance: _test_filter_redundant_provenance()
  },
  skip: {
    SummaryPublication: true
  }
};

function _test_finalize_edges() {
  return test.make_function_test({
    "finalizes-valid-edge": {
      "args": [
        {
          "e1": Object.assign(SummaryEdge.from_object({
            "id": "e1",
            "aras": ["infores:ara1"],
            "is_root": true,
            "knowledge_level": null,
            "description": null,
            "subject": "nb1",
            "object": "nb2",
            "predicate": "treats",
            "predicate_url": null,
            "predicate_rank": null,
            "provenance": [{ "infores": "infores:gtopdb", "records": [] }],
            "publications": {
              "trusted": [
                { "id": "PMID:1", "infores": "infores:gtopdb" },
                { "id": "PMID:1", "infores": "infores:gtopdb" }
              ]
            },
            "metadata": { "edge_bindings": ["eb1"], "inverted_id": null, "is_root": true },
            "trials": [],
            "drug_labels": [],
            "tags": {}
          }), {
            "supporting_text": { "PMID:1": { "text": "t", "subject": [1, 2], "object": [3, 4] } },
            "supporting_trials": { "NCT01": { "phase": 2 } },
            "qualifiers": null
          })
        },
        new SummaryErrors(true),
        "q1"
      ],
      "expected": {
        "edges": {
          "e1": {
            "id": "e1",
            "aras": ["infores:ara1"],
            "is_root": true,
            "knowledge_level": "trusted",
            "description": "*",
            "subject": "nb1",
            "object": "nb2",
            "predicate": "treats",
            "predicate_url": "https://biolink.github.io/biolink-model/treats/",
            "predicate_rank": 3,
            "provenance": [{ "infores": "infores:gtopdb", "records": [] }],
            "publications": {
              "trusted": [
                {
                  "id": "PMID:1",
                  "support": { "text": "t", "subject": [1, 2], "object": [3, 4] },
                  "infores": "infores:gtopdb"
                }
              ]
            },
            "metadata": { "edge_bindings": ["eb1"], "inverted_id": null, "is_root": true },
            "trials": ["NCT01"],
            "drug_labels": [],
            "source_time": null,
            "tags": {
              "e/ev/publications": { "id": "e/ev/publications", "description": { "name": "Publications", "description": "" } },
              "e/ev/clinical": { "id": "e/ev/clinical", "description": { "name": "Clinical Trials", "description": "" } },
              "e/ev/other": { "id": "e/ev/other", "description": { "name": "Other", "description": "" } },
              "e/q/q1": { "id": "e/q/q1", "description": { "name": "q1", "description": "" } },
              "e/pred/treats": { "id": "e/pred/treats", "description": { "name": "treats", "description": "" } }
            }
          }
        },
        "publications": {
          "PMID:1": {
            "type": "PMID",
            "url": "https://www.ncbi.nlm.nih.gov/pubmed/1",
            "infores": ["infores:gtopdb"]
          }
        },
        "trials": {
          "NCT01": {
            "phase": 2,
            "id": "NCT01",
            "url": "https://clinicaltrials.gov/ct2/show/NCT01"
          }
        },
        "drug_labels": {},
        "provenance": {
          "infores:gtopdb": {
            "name": "Guide to Pharmacology Database",
            "wiki": "https://github.com/NCATSTranslator/Translator-All/wiki/GtoPdb",
            "url": null,
            "knowledge_level": "trusted"
          }
        },
        "errors": []
      },
      post: _to_raw_output
    },
    "collects-drug-labels": {
      "args": [
        {
          "e1": Object.assign(SummaryEdge.from_object({
            "id": "e1",
            "aras": ["infores:ara1"],
            "is_root": true,
            "knowledge_level": null,
            "description": null,
            "subject": "nb1",
            "object": "nb2",
            "predicate": "treats",
            "predicate_url": null,
            "predicate_rank": null,
            "provenance": [{ "infores": "infores:multiomics-drugapprovals", "records": [] }],
            "publications": {},
            "metadata": { "edge_bindings": ["eb1"], "inverted_id": null, "is_root": true },
            "trials": [],
            "drug_labels": [
              { "id": "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "infores": "infores:multiomics-drugapprovals" },
              { "id": "dailymed:0b3f2a61-7c1d-4e58-9a44-abcdef012345", "infores": "infores:multiomics-drugapprovals" },
              { "id": "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "infores": "infores:multiomics-drugapprovals" },
              { "id": "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "infores": "infores:dailymed" }
            ],
            "tags": {}
          }), {
            "supporting_text": {},
            "supporting_trials": {},
            "qualifiers": null
          })
        },
        new SummaryErrors(true),
        "q1"
      ],
      "expected": {
        "edges": {
          "e1": {
            "id": "e1",
            "aras": ["infores:ara1"],
            "is_root": true,
            "knowledge_level": "trusted",
            "description": "*",
            "subject": "nb1",
            "object": "nb2",
            "predicate": "treats",
            "predicate_url": "https://biolink.github.io/biolink-model/treats/",
            "predicate_rank": 3,
            "provenance": [{ "infores": "infores:multiomics-drugapprovals", "records": [] }],
            "publications": {},
            "metadata": { "edge_bindings": ["eb1"], "inverted_id": null, "is_root": true },
            "trials": [],
            "drug_labels": [
              { "id": "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "infores": "infores:multiomics-drugapprovals" },
              { "id": "dailymed:0b3f2a61-7c1d-4e58-9a44-abcdef012345", "infores": "infores:multiomics-drugapprovals" },
              { "id": "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "infores": "infores:dailymed" }
            ],
            "source_time": null,
            "tags": {
              "e/ev/other": { "id": "e/ev/other", "description": { "name": "Other", "description": "" } },
              "e/q/q1": { "id": "e/q/q1", "description": { "name": "q1", "description": "" } },
              "e/pred/treats": { "id": "e/pred/treats", "description": { "name": "treats", "description": "" } }
            }
          }
        },
        "publications": {},
        "trials": {},
        "drug_labels": {
          "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab": {
            "url": "https://dailymed.nlm.nih.gov/dailymed/drugInfo.cfm?setid=e1ada3ec-c2c0-4f43-9b4b-1234567890ab",
            "infores": ["infores:multiomics-drugapprovals", "infores:dailymed"]
          },
          "dailymed:0b3f2a61-7c1d-4e58-9a44-abcdef012345": {
            "url": "https://dailymed.nlm.nih.gov/dailymed/drugInfo.cfm?setid=0b3f2a61-7c1d-4e58-9a44-abcdef012345",
            "infores": ["infores:multiomics-drugapprovals"]
          }
        },
        "provenance": {
          "infores:multiomics-drugapprovals": {
            "name": "Multiomics Drug Approvals KP API",
            "wiki": "https://github.com/NCATSTranslator/Translator-All/wiki/Multiomics-Drug-Approvals-KP",
            "url": null,
            "knowledge_level": "trusted"
          }
        },
        "errors": []
      },
      post: _to_raw_output
    },
    "tags-inverted-edge-with-actual-direction": {
      "args": [
        {
          "e1": Object.assign(SummaryEdge.from_object({
            "id": "e1",
            "aras": ["infores:ara1"],
            "is_root": true,
            "knowledge_level": null,
            "description": null,
            "subject": "nb1",
            "object": "nb2",
            "predicate": "treats",
            "predicate_url": null,
            "predicate_rank": null,
            "provenance": [{ "infores": "infores:gtopdb", "records": [] }],
            "publications": {},
            "metadata": { "edge_bindings": ["eb1"], "inverted_id": "e1-inv", "is_root": true },
            "trials": [],
            "drug_labels": [],
            "tags": {}
          }), {
            "supporting_text": {},
            "supporting_trials": {},
            "qualifiers": false
          })
        },
        new SummaryErrors(true),
        "q1"
      ],
      "expected": {
        "edges": {
          "e1": {
            "id": "e1",
            "aras": ["infores:ara1"],
            "is_root": true,
            "knowledge_level": "trusted",
            "description": "*",
            "subject": "nb2",
            "object": "nb1",
            "predicate": "treated by",
            "predicate_url": "https://biolink.github.io/biolink-model/treats/",
            "predicate_rank": 3,
            "provenance": [{ "infores": "infores:gtopdb", "records": [] }],
            "publications": {},
            "metadata": { "edge_bindings": ["eb1"], "inverted_id": "e1-inv", "is_root": true },
            "trials": [],
            "drug_labels": [],
            "source_time": null,
            "tags": {
              "e/ev/other": { "id": "e/ev/other", "description": { "name": "Other", "description": "" } },
              "e/q/q1": { "id": "e/q/q1", "description": { "name": "q1", "description": "" } },
              "e/pred/treated by": { "id": "e/pred/treated by", "description": { "name": "treated by", "description": "" } }
            }
          }
        },
        "publications": {},
        "trials": {},
        "drug_labels": {},
        "provenance": {
          "infores:gtopdb": {
            "name": "Guide to Pharmacology Database",
            "wiki": "https://github.com/NCATSTranslator/Translator-All/wiki/GtoPdb",
            "url": null,
            "knowledge_level": "trusted"
          }
        },
        "errors": []
      },
      post: _to_raw_output
    },
    "drops-edge-without-provenance": {
      "args": [
        {
          "e1": SummaryEdge.from_object({
            "id": "e1",
            "aras": ["infores:ara1", "infores:ara1"],
            "is_root": true,
            "knowledge_level": null,
            "description": null,
            "subject": "nb1",
            "object": "nb2",
            "predicate": "treats",
            "predicate_url": null,
            "predicate_rank": null,
            "provenance": [],
            "publications": {},
            "metadata": { "edge_bindings": ["eb1"], "inverted_id": null, "is_root": true },
            "trials": [],
            "drug_labels": [],
            "tags": {}
          })
        },
        new SummaryErrors(true),
        "q1"
      ],
      "expected": {
        "edges": {},
        "publications": {},
        "trials": {},
        "drug_labels": {},
        "provenance": {},
        "errors": [
          {
            "dropped": "edge",
            "reason": "edge_is_missing_properties",
            "agent": "infores:ara1",
            "count": 1,
            "items": [{ "edges": ["eb1"], "missing": ["provenance"] }]
          }
        ]
      },
      post: _to_raw_output
    },
    "drops-edge-with-unknown-infores-under-unknown-agent": {
      "args": [
        {
          "e1": Object.assign(SummaryEdge.from_object({
            "id": "e1",
            "aras": ["infores:ara1", "infores:ara2"],
            "is_root": true,
            "knowledge_level": null,
            "description": null,
            "subject": "nb1",
            "object": "nb2",
            "predicate": "treats",
            "predicate_url": null,
            "predicate_rank": null,
            "provenance": [{ "infores": "infores:not-real", "records": [] }],
            "publications": {},
            "metadata": { "edge_bindings": ["eb1"], "inverted_id": null, "is_root": true },
            "trials": [],
            "drug_labels": [],
            "tags": {}
          }), {
            "supporting_text": {},
            "supporting_trials": {},
            "qualifiers": null
          })
        },
        new SummaryErrors(true),
        "q1"
      ],
      "expected": {
        "edges": {},
        "publications": {},
        "trials": {},
        "drug_labels": {},
        "provenance": {},
        "errors": [
          {
            "dropped": "edge",
            "reason": "edge_source_has_unknown_infores",
            "agent": "unknown",
            "count": 1,
            "items": [{ "edges": ["eb1"], "infores": ["infores:not-real"] }]
          }
        ]
      },
      post: _to_raw_output
    }
  });
}

function _test_filter_redundant_provenance() {
  return test.make_function_test({
    "drops-sources-without-records-when-another-has-them": {
      "args": [
        {
          "provenance": [
            { "infores": "infores:a", "records": [] },
            { "infores": "infores:a", "records": ["https://example.org/a/1"] },
            { "infores": "infores:b", "records": [] }
          ]
        }
      ],
      "expected": {
        "provenance": [
          { "infores": "infores:a", "records": ["https://example.org/a/1"] },
          { "infores": "infores:b", "records": [] }
        ]
      }
    }
  });
}

function _to_raw_output({actual}) {
  for (const edge of Object.values(actual.edges)) {
    edge.tags = taglib.tags_to_raw_obj(edge);
  }
  for (const pid of Object.keys(actual.publications)) {
    actual.publications[pid] = actual.publications[pid].to_obj();
  }
  const { error_collector, ...finalized } = actual;
  return { ...finalized, "errors": error_collector.to_obj() };
}
