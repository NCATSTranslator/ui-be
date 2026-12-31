import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { run_test_files } from "./lib/file-runner.mjs";

const e2e_dir = join(dirname(fileURLToPath(import.meta.url)), "e2e");
const passed = await run_test_files("e2e", e2e_dir, process.argv.slice(2));
process.exit(passed ? 0 : 1);
