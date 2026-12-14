export { load_config, make_query_service };

import { pg } from "../../lib/postgres_preamble.mjs";
import { bootstrapConfig } from "../../lib/config.mjs";
import { QueryStorePostgres } from "../../stores/QueryStorePostgres.mjs";
import { QueryService } from "../../services/QueryService.mjs";

async function load_config() {
  if (process.argv.length < 3 || process.argv.length > 4) {
    throw new Error(`Unsupported number of args (${process.argv.length}) at startup. Exiting.`);
  }
  const [config_file, override_file = null] = process.argv.slice(2);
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
