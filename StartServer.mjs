'use strict'
import { logger } from './lib/logger.mjs';

import { bootstrapConfig } from './lib/config.mjs';

import { load_biolink } from './lib/biolink-model.mjs';
import { loadChebi } from './lib/chebi.mjs';
import { load_trapi } from './lib/trapi/core.mjs';
import { TranslatorService } from './services/TranslatorService.mjs';
import { ARSClient } from './lib/ARSClient.mjs';
import * as httpserver from './http_server.mjs';
import { AuthService } from './services/AuthService.mjs';
import { UserService } from './services/UserService.mjs';
import { QueryService } from './services/QueryService.mjs';
import { ARSCallbackxQueryServiceAdapter } from './adapters/ARSCallbackxQueryServiceAdapter.mjs';

import { SessionStorePostgres } from './stores/SessionStorePostgres.mjs';
import { UserStorePostgres } from './stores/UserStorePostgres.mjs';
import { pg } from './lib/postgres_preamble.mjs';
import { UserPreferenceStorePostgres } from './stores/UserPreferenceStorePostgres.mjs';
import { UserSavedDataStorePostgres } from './stores/UserSavedDataStorePostgres.mjs';
import { CanvasStorePostgres } from './stores/CanvasStorePostgres.mjs';
import { QueryStorePostgres } from './stores/QueryStorePostgres.mjs';
import { ApiKeyStorePostgres } from './stores/ApiKeyStorePostgres.mjs';
import { UserEntityStorePostgres } from './stores/UserEntityStorePostgres.mjs';
import { FilterStateStorePostgres } from './stores/FilterStateStorePostgres.mjs';
import { QueryViewStorePostgres } from './stores/QueryViewStorePostgres.mjs';


// Load the config asap as basically everything depends on it
const SERVER_CONFIG = await (async function() {
  let basefile, overrides = null;
  if (process.argv.length === 3) {
    basefile = process.argv[2];
  } else if (process.argv.length === 4) {
    basefile = process.argv[2];
    overrides = process.argv[3]
  } else {
    throw new Error(`Unsupported number of args (${process.argv.length}) at startup. Exiting.`);
  }
  return bootstrapConfig(basefile, overrides);
})();
logger.level = SERVER_CONFIG.log_level;

await load_biolink(SERVER_CONFIG.biolink);
await load_trapi(SERVER_CONFIG.trapi);
await loadChebi();

// Bootstrap the translator service.
// All these bootstraps feel kludgy.

const TRANSLATOR_SERVICE = await (async function (config) {
  let query_client = null;
  if (config.ars_endpoint.host === "mock") {
    const client_module = await import("./mock/client.mjs");
    query_client = new client_module.ARSClient(config.ars_endpoint.data_path);
  } else {
    query_client = new ARSClient(config.ars_endpoint, config.secrets.hmac.key);
  }
  return new TranslatorService(query_client);
})(SERVER_CONFIG);

// Bootstrap the auth service
const AUTH_SERVICE = (function (config) {
  const dbPool = new pg.Pool({
    ...config.storage.pg,
    password: config.secrets.pg.password,
    ssl: config.db_conn.ssl
  });
  return new AuthService({
    tokenTTLSec: config.sessions.token_ttl_sec,
    sessionAbsoluteTTLSec: config.sessions.session_absolute_ttl_sec,
    sessionMaxIdleTimeSec: config.sessions.session_max_idle_time_sec,
    loginRequestTTLSec: config.sessions.login_request_ttl_sec,
    apiKeyTouchIntervalSec: config.sessions.api_key_touch_interval_sec
  },
  new SessionStorePostgres(dbPool),
  new UserStorePostgres(dbPool),
  new ApiKeyStorePostgres(dbPool));
})(SERVER_CONFIG);

/* Session auth checking is controlled from here so the HTTP layer and SessionController stay
 * untouched. Setting "auth_check": false enables a bypass that ensures a fixed test user exists in
 * the DB and makes every request resolve to it; any other value (or its absence) leaves normal auth
 * in place. As a safety rail, disabling auth is only permitted under the mock configuration
 * (ars_endpoint.host === "mock"): anywhere else we refuse to start so a real deployment can never
 * accidentally run with session auth turned off. */
const IS_MOCK_CONFIG = SERVER_CONFIG.ars_endpoint.host === 'mock';
let MOCK_USER = null;
if (SERVER_CONFIG.auth_check === false) {
  if (!IS_MOCK_CONFIG) {
    throw new Error('Refusing to start: "auth_check" is false but this is not the mock '
      + 'configuration (ars_endpoint.host !== "mock"). Session auth may only be disabled under mock.');
  }
  const { bypassSessionAuth } = await import('./mock/auth.mjs');
  MOCK_USER = await bypassSessionAuth(AUTH_SERVICE);
}

// Bootstrap the user service
const USER_SERVICE = (function (config) {
  const dbPool = new pg.Pool({
    ...config.storage.pg,
    password: config.secrets.pg.password,
    ssl: config.db_conn.ssl
  });
  return new UserService(
    new UserStorePostgres(dbPool),
    new UserPreferenceStorePostgres(dbPool),
    new UserSavedDataStorePostgres(dbPool),
    new CanvasStorePostgres(dbPool),
    new ApiKeyStorePostgres(dbPool),
    new UserEntityStorePostgres(dbPool),
    new FilterStateStorePostgres(dbPool),
    new QueryViewStorePostgres(dbPool),
    config.secrets.hmac.key,
    TRANSLATOR_SERVICE
  );
})(SERVER_CONFIG);

const QUERY_SERVICE = (function (config) {
  const dbPool = new pg.Pool({
    ...config.storage.pg,
    password: config.secrets.pg.password,
    ssl: config.db_conn.ssl
  });
  return new QueryService(new QueryStorePostgres(dbPool),
                          new ARSCallbackxQueryServiceAdapter());
})(SERVER_CONFIG);
if (MOCK_USER !== null) {
  const { seed_mock_queries } = await import('./mock/seed.mjs');
  await seed_mock_queries(TRANSLATOR_SERVICE.queryClient, QUERY_SERVICE, USER_SERVICE, MOCK_USER.id);
}
logger.info({
  config: {
    ...SERVER_CONFIG,
    secrets: undefined,
    frontend: { ...SERVER_CONFIG.frontend, cached_queries: undefined }
  }
}, 'server_started');

// TODO: Process lifecycle is unhandled.
//   - The Postgres pools have no 'error' listener, so a lost idle connection crashes the process.
//   - There is no uncaughtException handler, so the last output of a crash is a plain-text stack trace.
//   - There is no SIGTERM/SIGINT drain, and entrypoint.sh starts node without exec, so node never
//     receives SIGTERM in the container.
httpserver.start_server(SERVER_CONFIG, {
  translatorService: TRANSLATOR_SERVICE,
  authService: AUTH_SERVICE,
  userService: USER_SERVICE,
  queryService: QUERY_SERVICE
});
