export { main, _parse_max_expired_percent };

import { parseArgs } from "node:util";
import * as cmn from "../../lib/common.mjs";
import { logger } from "../../lib/logger.mjs";
import { ars_status_to_query_status } from "../../lib/ARSClient.mjs";
import { ARS_BATCH_SIZE, is_main, load_config, make_query_service, make_translator_service } from "./cron-common.mjs";

const _DEFAULT_MAX_EXPIRED_PERCENT = "50";
const _MIN_ANSWERED_COUNT = 10;

async function main(translator_service, query_service, max_expired_percent) {
  const expired_pks = [];
  let answered_count = 0;
  let after_id = 0;
  while (true) {
    const page = await query_service.get_query_ids_by_status(cmn.QUERY_STATUS.COMPLETE, after_id, ARS_BATCH_SIZE);
    if (cmn.is_array_empty(page)) {
      break;
    }
    after_id = page[page.length - 1].id;
    const [_, ars_records] = await translator_service.get_notification_statuses(page.map(query => query.pk));
    const records = new Map(ars_records.map(record => [record.pk, record]));
    for (const query of page) {
      const record = records.get(query.pk);
      if (record === undefined) {
        continue;
      }
      answered_count += 1;
      if (ars_status_to_query_status(record.status) === cmn.QUERY_STATUS.EXPIRED) {
        expired_pks.push(query.pk);
      }
    }
  }
  if (answered_count >= _MIN_ANSWERED_COUNT
      && expired_pks.length * 100 > answered_count * max_expired_percent) {
    throw new Error(`The ARS has no record of ${expired_pks.length} of ${answered_count} complete queries, `
      + `which is over the limit of ${max_expired_percent}%. No query was expired.`);
  }
  if (cmn.is_array_empty(expired_pks)) {
    return 0;
  }
  return query_service.set_query_status(expired_pks, cmn.QUERY_STATUS.COMPLETE, cmn.QUERY_STATUS.EXPIRED);
}

function _parse_max_expired_percent(text) {
  const percent = Number(text);
  if (text.trim() === "" || !(percent >= 0 && percent <= 100)) {
    throw new Error(`--max-expired-percent must be a number from 0 to 100, but got: ${text}`);
  }
  return percent;
}

if (is_main(import.meta.url)) {
  let query_service = null;
  try {
    const { values: options, positionals: file_args } = parseArgs({
      options: { "max-expired-percent": { type: "string", default: _DEFAULT_MAX_EXPIRED_PERCENT } },
      allowPositionals: true
    });
    const max_expired_percent = _parse_max_expired_percent(options["max-expired-percent"]);
    const config = await load_config(file_args);
    logger.level = config.log_level;
    const translator_service = make_translator_service(config);
    query_service = make_query_service(config);
    const expire_count = await main(translator_service, query_service, max_expired_percent);
    logger.info({ expire_count: expire_count }, "queries_expired");
  } catch (err) {
    logger.error({ err: err }, "query_expire_failed");
    process.exitCode = 1;
  } finally {
    if (query_service !== null) {
      await query_service.stop();
    }
  }
}
