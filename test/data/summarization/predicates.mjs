export { suite }

import * as test from "#test/lib/common.mjs";

const suite = {
  tests: {
    get_kedge_qualifiers: _test_get_kedge_qualifiers()
  },
  skip: {
    gen_qualified_predicate: true,
    get_most_specific_predicate: true,
    is_predicate_inverted: true
  }
};

function _test_get_kedge_qualifiers() {
  return test.make_function_test({
    "qualifiers_keyed_by_type": {
      "args": [{
        subject: "CHEBI:1",
        predicate: "biolink:affects",
        object: "NCBIGene:1",
        qualifiers: [
          { qualifier_type_id: "biolink:qualified_predicate", qualifier_value: "biolink:causes" },
          { qualifier_type_id: "biolink:object_aspect_qualifier", qualifier_value: "activity_or_abundance" },
          { qualifier_type_id: "biolink:object_direction_qualifier", qualifier_value: "increased" }
        ]
      }],
      "expected": {
        "qualified predicate": "causes",
        "object aspect qualifier": "activity or abundance",
        "object direction qualifier": "increased"
      }
    },
    "empty_qualifiers": {
      "args": [{
        subject: "CHEBI:1",
        predicate: "biolink:affects",
        object: "NCBIGene:1",
        qualifiers: []
      }],
      "expected": null
    },
    "missing_qualifiers": {
      "args": [{
        subject: "CHEBI:1",
        predicate: "biolink:affects",
        object: "NCBIGene:1"
      }],
      "expected": null
    },
    "null_qualifiers": {
      "args": [{
        subject: "CHEBI:1",
        predicate: "biolink:affects",
        object: "NCBIGene:1",
        qualifiers: null
      }],
      "expected": null
    },
    "qualifier_without_value": {
      "args": [{
        subject: "CHEBI:1",
        predicate: "biolink:affects",
        object: "NCBIGene:1",
        qualifiers: [
          { qualifier_type_id: "biolink:object_aspect_qualifier" }
        ]
      }],
      "expected": null
    }
  });
}
