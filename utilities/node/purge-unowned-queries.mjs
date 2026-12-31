import { logger } from "../../lib/logger.mjs";
import { load_config, make_query_service } from "./cron-common.mjs";

const query_service = make_query_service(await load_config());

try {
  const delete_count = await query_service.delete_unowned_queries();
  logger.info({ delete_count: delete_count }, "queries_purged");
} catch (err) {
  logger.error({ err: err }, "query_purge_failed");
  process.exitCode = 1;
} finally {
  await query_service.stop();
}
