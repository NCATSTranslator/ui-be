export { test_query }

import * as test from "#test/lib/common.mjs";

async function test_query() {
  await test.module_test({
    "module_path": "#model/Query.mjs",
    "suite_path": "#test/data/Query.mjs"
  });
}
