export { test_once_registry }

import * as test from "#test/lib/common.mjs";

async function test_once_registry() {
  await test.module_test({
    "module_path": "#lib/OnceRegistry.mjs",
    "suite_path": "#test/data/OnceRegistry.mjs"
  });
}
