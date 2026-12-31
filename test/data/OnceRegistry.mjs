export { suite }

import * as test from "#test/lib/common.mjs";

const suite = {
  tests: {
    OnceRegistry: _test_once_registry()
  }
};

function _test_once_registry() {
  return test.make_class_test({
    "claims-a-new-key-only-once": {
      "class_constructor": {
        "args": [2]
      },
      "steps": [
        { "method": "claim", "args": ["unknown_chebi_role CHEBI:1"], "expected": true },
        { "method": "claim", "args": ["unknown_chebi_role CHEBI:1"], "expected": false },
        { "method": "is_full", "args": [], "expected": false }
      ]
    },
    "refuses-new-keys-once-full": {
      "class_constructor": {
        "args": [2]
      },
      "steps": [
        { "method": "claim", "args": ["unknown_chebi_role CHEBI:1"], "expected": true },
        { "method": "is_full", "args": [], "expected": false },
        { "method": "claim", "args": ["unknown_chebi_role CHEBI:2"], "expected": true },
        { "method": "is_full", "args": [], "expected": true },
        { "method": "claim", "args": ["unknown_chebi_role CHEBI:3"], "expected": false },
        { "method": "claim", "args": ["unknown_chebi_role CHEBI:1"], "expected": false },
        { "method": "is_full", "args": [], "expected": true }
      ]
    },
    "zero-max-keys-throws": {
      "class_constructor": {
        "args": [0],
        "expected": TypeError
      }
    },
    "non-integer-max-keys-throws": {
      "class_constructor": {
        "args": ["2"],
        "expected": TypeError
      }
    }
  });
}
