export {test_summary_errors}

import * as test from "#test/lib/common.mjs";

async function test_summary_errors() {
  await test.module_test({
    "module_path": "#lib/summarization/SummaryErrors.mjs",
    "suite_path": "#test/data/summarization/SummaryErrors.mjs"
  });
}
