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
      args: [null],
      expected: null
    },
    missing_undefined: {
      args: [undefined],
      expected: null
    },
    zero: {
      args: [0],
      expected: 'No Results'
    },
    one: {
      args: [1],
      expected: '1+'
    },
    below_ten: {
      args: [9],
      expected: '1+'
    },
    ten: {
      args: [10],
      expected: '10+'
    },
    below_fifty: {
      args: [49],
      expected: '10+'
    },
    fifty: {
      args: [50],
      expected: '50+'
    },
    below_one_hundred: {
      args: [99],
      expected: '50+'
    },
    one_hundred: {
      args: [100],
      expected: '100+'
    },
    rounds_down_to_one_hundred: {
      args: [147],
      expected: '100+'
    },
    rounds_down_to_one_hundred_fifty: {
      args: [166],
      expected: '150+'
    },
    rounds_down_to_nine_hundred_fifty: {
      args: [960],
      expected: '950+'
    }
  });
}
