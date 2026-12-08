export { test_move_drug_labels_out_of_edge_publications }

import * as test from "#test/lib/common.mjs";

async function test_move_drug_labels_out_of_edge_publications() {
  await test.module_test({
    "module_path": "../../utilities/migrations/1796686788078.move_drug_labels_out_of_edge_publications.mjs",
    "suite_path": "#test/data/migrations/move-drug-labels-out-of-edge-publications.mjs"
  });
}
