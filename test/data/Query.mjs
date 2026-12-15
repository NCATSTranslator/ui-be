export { suite }

import * as test from "#test/lib/common.mjs";

const suite = {
  tests: {
    _approximate_count: _test_approximate_count()
  },
  skip: {
    Query: true,
    QueryMetadata: true,
    gen_user_query: true,
    QUERY_REQUEST_MAX_BYTES: true
  }
};

function _test_approximate_count() {
  return test.make_function_test({
    missing_null: {
      args: [null, 'Results'],
      expected: null
    },
    missing_undefined: {
      args: [undefined, 'Results'],
      expected: null
    },
    zero: {
      args: [0, 'Results'],
      expected: 'No Results'
    },
    one: {
      args: [1, 'Results'],
      expected: '1+ Results'
    },
    below_ten: {
      args: [9, 'Results'],
      expected: '1+ Results'
    },
    ten: {
      args: [10, 'Results'],
      expected: '10+ Results'
    },
    below_fifty: {
      args: [49, 'Results'],
      expected: '10+ Results'
    },
    fifty: {
      args: [50, 'Results'],
      expected: '50+ Results'
    },
    below_one_hundred: {
      args: [99, 'Results'],
      expected: '50+ Results'
    },
    one_hundred: {
      args: [100, 'Results'],
      expected: '100+ Results'
    },
    rounds_down_to_one_hundred: {
      args: [147, 'Results'],
      expected: '100+ Results'
    },
    rounds_down_to_one_hundred_fifty: {
      args: [166, 'Results'],
      expected: '150+ Results'
    },
    rounds_down_to_nine_hundred_fifty: {
      args: [960, 'Results'],
      expected: '950+ Results'
    },
    paths_zero: {
      args: [0, 'Paths'],
      expected: 'No Paths'
    },
    paths_below_ten: {
      args: [8, 'Paths'],
      expected: '1+ Paths'
    },
    paths_below_fifty: {
      args: [37, 'Paths'],
      expected: '10+ Paths'
    },
    paths_rounds_down_to_nine_hundred_fifty: {
      args: [960, 'Paths'],
      expected: '950+ Paths'
    },
    paths_missing: {
      args: [null, 'Paths'],
      expected: null
    }
  });
}
