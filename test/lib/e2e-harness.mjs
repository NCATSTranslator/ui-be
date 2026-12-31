export {
  start_scratch_database, start_fake_ars, run_cron_script, read_log_lines, empty_tables, store_queries, read_queries
}

import http from "node:http";
import { execFileSync, spawn } from "node:child_process";
import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { pg } from "#lib/postgres_preamble.mjs";
import { logger } from "#lib/logger.mjs";
import { Migration_1741727990595 } from "../../utilities/migrations/1741727990595.add_tables_to_support_multi_query_management.mjs";
import { Migration_1792621918157 } from "../../utilities/migrations/1792621918157.create_user_filter_state_table.mjs";
import { Migration_1793047193744 } from "../../utilities/migrations/1793047193744.create_query_view_table.mjs";
import { Migration_1793218190293 } from "../../utilities/migrations/1793218190293.create_query_working_view_table.mjs";
import { Migration_1795552209969 } from "../../utilities/migrations/1795552209969.add_unique_index_on_queries_pk.mjs";

const _REPO_ROOT = join(dirname(fileURLToPath(import.meta.url)), "..", "..");
const _BASE_CONFIG = "configurations/mock.json";
const _POSTGRES_IMAGE = "postgres:15.5";
const _DATABASE_USER = "app_data";
const _DATABASE_NAME = "app_data";
const _READY_POLL_MS = 200;
const _READY_TIMEOUT_MS = 30000;
const _TABLES_WITHOUT_A_MIGRATION_SQL = `
  CREATE TABLE users (
    id UUID PRIMARY KEY,
    name TEXT NOT NULL,
    email TEXT NOT NULL UNIQUE,
    time_created TIMESTAMPTZ NOT NULL DEFAULT now(),
    time_updated TIMESTAMPTZ NOT NULL DEFAULT now(),
    profile_pic_url TEXT,
    data JSONB,
    deleted BOOLEAN NOT NULL DEFAULT false
  );
  CREATE TABLE user_saved_data (
    id SERIAL PRIMARY KEY,
    user_id UUID NOT NULL,
    save_type TEXT,
    label TEXT,
    notes TEXT,
    ars_pkey UUID,
    object_ref TEXT,
    time_created TIMESTAMPTZ NOT NULL DEFAULT CURRENT_TIMESTAMP,
    time_updated TIMESTAMPTZ NOT NULL DEFAULT CURRENT_TIMESTAMP,
    data JSONB,
    deleted BOOLEAN DEFAULT false
  );
  CREATE INDEX user_saved_data_ars_pkey_idx ON user_saved_data (ars_pkey);
  CREATE INDEX user_saved_data_label_idx ON user_saved_data (label);
  CREATE INDEX user_saved_data_save_type_idx ON user_saved_data (save_type);
  CREATE INDEX user_saved_data_user_id_idx ON user_saved_data (user_id);`;
const _MIGRATIONS = [
  Migration_1741727990595,
  Migration_1792621918157,
  Migration_1793047193744,
  Migration_1793218190293,
  Migration_1795552209969
];

async function start_scratch_database() {
  logger.level = "silent";
  const container = `ui-be-e2e-${process.pid}`;
  execFileSync("docker", [
    "run", "--detach", "--rm", "--name", container,
    "--env", `POSTGRES_USER=${_DATABASE_USER}`,
    "--env", `POSTGRES_DB=${_DATABASE_NAME}`,
    "--env", "POSTGRES_HOST_AUTH_METHOD=trust",
    "--tmpfs", "/var/lib/postgresql/data",
    "--publish", "127.0.0.1::5432",
    _POSTGRES_IMAGE
  ], { stdio: "pipe" });
  process.once("exit", () => _remove_container(container));
  const port = execFileSync("docker", ["port", container, "5432/tcp"]).toString().trim().split(":").pop();
  const pool = new pg.Pool({
    host: "127.0.0.1",
    port: port,
    user: _DATABASE_USER,
    database: _DATABASE_NAME,
    ssl: false
  });
  pool.on("error", () => {});
  await _wait_until_ready(pool);
  await pool.query(_TABLES_WITHOUT_A_MIGRATION_SQL);
  for (const migration of _MIGRATIONS) {
    await new migration(pool).execute();
  }
  return {
    pool: pool,
    port: port,
    stop: async () => {
      await pool.end();
      _remove_container(container);
    }
  };
}

async function start_fake_ars(answer) {
  const requests = [];
  const server = http.createServer((req, res) => {
    let request_body = "";
    req.on("data", (chunk) => { request_body += chunk; });
    req.on("end", async () => {
      requests.push({ method: req.method, path: req.url, pks: JSON.parse(request_body).pks });
      const { status, body } = await answer();
      res.statusCode = status;
      res.setHeader("content-type", "application/json");
      res.end(body);
    });
  });
  await new Promise((resolve) => server.listen(0, "127.0.0.1", resolve));
  return {
    host: `127.0.0.1:${server.address().port}`,
    requests: requests,
    stop: () => new Promise((resolve) => server.close(resolve))
  };
}

async function run_cron_script(script, database_port, ars_host, script_args, config_overrides = {}) {
  const config_dir = mkdtempSync(join(tmpdir(), "ui-be-e2e-"));
  const override_file = join(config_dir, "override.json");
  writeFileSync(override_file, JSON.stringify({
    pg_host: "127.0.0.1",
    db_conn: { ssl: false },
    storage: { pg: { port: database_port } },
    ars_endpoint: { protocol: "http", host: ars_host, notification_uri: "/ars/api/get_status" },
    ...config_overrides
  }));
  try {
    return await new Promise((resolve, reject) => {
      const child = spawn(process.execPath,
        [`utilities/node/${script}.mjs`, _BASE_CONFIG, override_file, ...script_args], { cwd: _REPO_ROOT });
      let stdout = "";
      let stderr = "";
      child.stdout.on("data", (chunk) => { stdout += chunk; });
      child.stderr.on("data", (chunk) => { stderr += chunk; });
      child.on("error", reject);
      child.on("close", (exit_code) => resolve({ exit_code: exit_code, stdout: stdout, stderr: stderr }));
    });
  } finally {
    rmSync(config_dir, { recursive: true, force: true });
  }
}

function read_log_lines(stdout) {
  return stdout.split("\n").filter((line) => line !== "").map((line) => {
    const { time, pid, hostname, err, ...fields } = JSON.parse(line);
    if (err === undefined) {
      return fields;
    }
    const log_error = { type: err.type, message: err.message };
    if (err.upstreamError !== undefined) {
      log_error.upstreamError = { type: err.upstreamError.type };
      if (err.upstreamError.body !== undefined) {
        log_error.upstreamError.body = err.upstreamError.body;
      }
    }
    return { ...fields, err: log_error };
  });
}

async function empty_tables(pool) {
  await pool.query(`
    TRUNCATE queries, query_to_user, query_view, query_working_view, user_filter_state, user_saved_data, users
    RESTART IDENTITY;`);
}

async function store_queries(pool, queries) {
  await empty_tables(pool);
  for (const query of queries) {
    await pool.query(`
      INSERT INTO queries (pk, status, time_updated, metadata)
      VALUES ($1, $2, NOW() - make_interval(mins => $3), $4);`,
      [query.pk, query.status, query.minutes_since_update, query.metadata]);
  }
}

async function read_queries(pool) {
  const stored = await pool.query(`
    SELECT pk, status, metadata, time_updated > NOW() - INTERVAL '1 minute' AS was_updated
    FROM queries
    ORDER BY pk;`);
  return stored.rows;
}

async function _wait_until_ready(pool) {
  const deadline = Date.now() + _READY_TIMEOUT_MS;
  while (true) {
    try {
      await pool.query("SELECT 1");
      return;
    } catch (err) {
      if (Date.now() > deadline) {
        throw new Error(`Scratch database was not ready after ${_READY_TIMEOUT_MS} ms: ${err.message}`);
      }
      await new Promise((resolve) => setTimeout(resolve, _READY_POLL_MS));
    }
  }
}

function _remove_container(container) {
  try {
    execFileSync("docker", ["rm", "--force", container], { stdio: "pipe" });
  } catch (err) {
    return;
  }
}
