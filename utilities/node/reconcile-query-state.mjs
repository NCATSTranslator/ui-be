export { main };

import { realpathSync } from "node:fs";
import { fileURLToPath } from "node:url";
import * as cmn from "../../lib/common.mjs";
import { ARSClient, merged_versions_to_aras } from "../../lib/ARSClient.mjs";
import { TranslatorService } from "../../services/TranslatorService.mjs";
import { load_config, make_query_service } from "./cron-common.mjs";

const _ARS_BATCH_SIZE = 200;

async function main(translator_service, query_service) {
  const stale_queries = await query_service.get_stale_queries();
  let update_count = 0;
  for (let i = 0; i < stale_queries.length; i += _ARS_BATCH_SIZE) {
    const batch = stale_queries.slice(i, i + _ARS_BATCH_SIZE);
    const [_, ars_records] = await translator_service.get_notification_statuses(batch.map(query => query.pk));
    const records = new Map(ars_records.map(record => [record.pk, record]));
    const updates = [];
    for (const query of batch) {
      const record = records.get(query.pk);
      if (record === undefined) {
        continue;
      }
      const status = _ars_status_to_query_status(record.status);
      if (status === cmn.QUERY_STATUS.EXPIRED || status === cmn.QUERY_STATUS.UNKNOWN) {
        continue;
      }
      const ars_aras = record.merged_list === null ? [] : merged_versions_to_aras(record.merged_list);
      const has_new_aras = ars_aras.length > query.metadata.aras.length;
      if (status !== query.status || has_new_aras) {
        query.status = status;
        if (has_new_aras) {
          query.metadata.aras = ars_aras;
        }
        if (!cmn.is_missing(record.stats)) {
          query.metadata.stats = {
            result_count: record.stats.results,
            aux_graph_count: record.stats.auxiliary_graphs
          };
        }
        updates.push(query);
      }
    }
    if (!cmn.is_array_empty(updates)) {
      update_count += await query_service.UNSAFE_update_stale_queries(updates);
    }
  }
  const timeout_count = await query_service.time_out_queries();
  return { update_count: update_count, timeout_count: timeout_count };
}

function _ars_status_to_query_status(ars_status) {
  switch(ars_status) {
    case "Done": return cmn.QUERY_STATUS.COMPLETE;
    case "Running": return cmn.QUERY_STATUS.RUNNING;
    case "Error": return cmn.QUERY_STATUS.ERROR;
    case null: return cmn.QUERY_STATUS.EXPIRED;
    default: return cmn.QUERY_STATUS.UNKNOWN;
  }
}

if (realpathSync(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const config = await load_config();
  const translator_service = new TranslatorService(new ARSClient(config.ars_endpoint, config.secrets.hmac.key));
  const query_service = make_query_service(config);
  try {
    const { update_count, timeout_count } = await main(translator_service, query_service);
    if (update_count > 0) {
      console.log(`Updated ${update_count} rows`);
    }
    if (timeout_count > 0) {
      console.log(`Timed out ${timeout_count} queries`);
    }
  } catch (err) {
    console.error(`Error occurred: ${err}`);
    process.exitCode = 1;
  } finally {
    await query_service.stop();
  }
}
