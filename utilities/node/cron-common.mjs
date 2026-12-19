export { ARS_BATCH_SIZE, is_main, load_config, make_query_service, make_translator_service };

import { realpathSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { pg } from "../../lib/postgres_preamble.mjs";
import { bootstrapConfig } from "../../lib/config.mjs";
import { ARSClient } from "../../lib/ARSClient.mjs";
import { QueryStorePostgres } from "../../stores/QueryStorePostgres.mjs";
import { QueryService } from "../../services/QueryService.mjs";
import { TranslatorService } from "../../services/TranslatorService.mjs";

const ARS_BATCH_SIZE = 200;

function is_main(module_url) {
  return realpathSync(process.argv[1]) === fileURLToPath(module_url);
}

async function load_config(file_args = process.argv.slice(2)) {
  if (file_args.length < 1 || file_args.length > 2) {
    throw new Error(`Unsupported number of config file args (${file_args.length}) at startup. Exiting.`);
  }
  const [config_file, override_file = null] = file_args;
  return bootstrapConfig(config_file, override_file);
}

function make_query_service(config) {
  const db_pool = new pg.Pool({
    ...config.storage.pg,
    password: config.secrets.pg.password,
    ssl: config.db_conn.ssl
  });
  return new QueryService(new QueryStorePostgres(db_pool), null);
}

function make_translator_service(config) {
  return new TranslatorService(new ARSClient(config.ars_endpoint, config.secrets.hmac.key));
}
