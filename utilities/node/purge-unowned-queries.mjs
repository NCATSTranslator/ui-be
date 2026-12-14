import { load_config, make_query_service } from "./cron-common.mjs";

const query_service = make_query_service(await load_config());

try {
  const delete_count = await query_service.delete_unowned_queries();
  console.log(`Deleted ${delete_count} unowned queries`);
} catch (err) {
  console.error(`Error occurred: ${err}`);
  process.exitCode = 1;
} finally {
  await query_service.stop();
}
