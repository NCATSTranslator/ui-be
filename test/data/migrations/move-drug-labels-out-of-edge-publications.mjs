export { suite }

import * as test from "#test/lib/common.mjs";

const suite = {
  tests: {
    _move_drug_labels: _test_move_drug_labels()
  },
  skip: {
    Migration_1796686788078: true
  }
};

function _test_move_drug_labels() {
  return test.make_function_test({
    "moves_drug_approvals_dailymed_and_keeps_the_rest": {
      "args": [{
        "id": "e1",
        "predicate": "treats",
        "publications": {
          "trusted": [
            { "id": "PMID:1", "support": null, "infores": "infores:multiomics-drugapprovals" },
            { "id": "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "support": null, "infores": "infores:multiomics-drugapprovals" },
            { "id": "dailymed:0b3f2a61-7c1d-4e58-9a44-abcdef012345", "support": null, "infores": "infores:dailymed" }
          ]
        },
        "trials": ["NCT1"]
      }],
      "expected": {
        "id": "e1",
        "predicate": "treats",
        "publications": {
          "trusted": [
            { "id": "PMID:1", "support": null, "infores": "infores:multiomics-drugapprovals" },
            { "id": "dailymed:0b3f2a61-7c1d-4e58-9a44-abcdef012345", "support": null, "infores": "infores:dailymed" }
          ]
        },
        "trials": ["NCT1"],
        "drug_labels": [
          { "id": "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "infores": "infores:multiomics-drugapprovals" }
        ]
      }
    },
    "drops_a_group_left_empty": {
      "args": [{
        "id": "e1",
        "publications": {
          "trusted": [
            { "id": "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "support": null, "infores": "infores:multiomics-drugapprovals" }
          ],
          "inferred": [
            { "id": "PMID:2", "support": null, "infores": "infores:semmeddb" }
          ]
        }
      }],
      "expected": {
        "id": "e1",
        "publications": {
          "inferred": [
            { "id": "PMID:2", "support": null, "infores": "infores:semmeddb" }
          ]
        },
        "drug_labels": [
          { "id": "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "infores": "infores:multiomics-drugapprovals" }
        ]
      }
    },
    "lists_a_label_found_in_two_groups_once": {
      "args": [{
        "id": "e1",
        "publications": {
          "trusted": [
            { "id": "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "support": null, "infores": "infores:multiomics-drugapprovals" },
            { "id": "dailymed:0b3f2a61-7c1d-4e58-9a44-abcdef012345", "support": null, "infores": "infores:multiomics-drugapprovals" }
          ],
          "inferred": [
            { "id": "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "support": null, "infores": "infores:multiomics-drugapprovals" }
          ]
        }
      }],
      "expected": {
        "id": "e1",
        "publications": {},
        "drug_labels": [
          { "id": "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "infores": "infores:multiomics-drugapprovals" },
          { "id": "dailymed:0b3f2a61-7c1d-4e58-9a44-abcdef012345", "infores": "infores:multiomics-drugapprovals" }
        ]
      }
    },
    "keeps_a_doubled_prefix_id_as_is": {
      "args": [{
        "id": "e1",
        "publications": {
          "trusted": [
            { "id": "dailymed:dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "support": null, "infores": "infores:multiomics-drugapprovals" }
          ]
        }
      }],
      "expected": {
        "id": "e1",
        "publications": {},
        "drug_labels": [
          { "id": "dailymed:dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "infores": "infores:multiomics-drugapprovals" }
        ]
      }
    },
    "adds_an_empty_list_when_there_are_no_labels": {
      "args": [{
        "id": "e1",
        "publications": {
          "trusted": [
            { "id": "PMID:1", "support": null, "infores": "infores:semmeddb" }
          ]
        }
      }],
      "expected": {
        "id": "e1",
        "publications": {
          "trusted": [
            { "id": "PMID:1", "support": null, "infores": "infores:semmeddb" }
          ]
        },
        "drug_labels": []
      }
    },
    "leaves_an_already_converted_edge_unchanged": {
      "args": [{
        "id": "e1",
        "publications": {
          "trusted": [
            { "id": "PMID:1", "support": null, "infores": "infores:semmeddb" }
          ]
        },
        "drug_labels": [
          { "id": "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "infores": "infores:multiomics-drugapprovals" }
        ]
      }],
      "expected": {
        "id": "e1",
        "publications": {
          "trusted": [
            { "id": "PMID:1", "support": null, "infores": "infores:semmeddb" }
          ]
        },
        "drug_labels": [
          { "id": "dailymed:e1ada3ec-c2c0-4f43-9b4b-1234567890ab", "infores": "infores:multiomics-drugapprovals" }
        ]
      }
    }
  });
}
