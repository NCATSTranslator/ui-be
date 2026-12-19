#!/usr/bin/env node
/* Load benchmark for the query result endpoint: GET /api/v1/query/{pk}/result.
 *
 * Give it a server and the pks it may fetch. It knows nothing about what is behind the server
 * (mock ARS, CI, a deployed instance); the pks only have to be ones that server can answer.
 *
 *   npm run perf-result -- --host http://localhost:8386 <pk> <pk> ...
 *   npm run perf-result -- --host http://localhost:8386 --pks-file pks.txt -c 1,2,4 -n 200 -o test/results/fetch
 *
 * What a run does:
 *   1. Probe: one request per pk, one at a time. Confirms each pk answers, records its result
 *      count and response size, and warms the server. A pk that fails is dropped; one that
 *      returns no results is kept but called out, because an unknown pk can look like that.
 *   2. One stage per --concurrency value. A stage keeps that many requests in flight (closed
 *      loop: a worker sends its next request the moment the last one returns), drawing pks from
 *      a shuffled deck so every pk is fetched equally often. The first --warmup completions are
 *      discarded, then requests are measured until --requests of them completed or --duration
 *      elapsed. Requests still in flight at that point are left to finish, uncounted, before the
 *      next stage starts, so one stage's work never lands in the next one's numbers.
 *
 * Statistics are over requests that completed inside the measured window. Throughput counts
 * successes only; latency excludes failures. See stats.mjs for how the intervals are built.
 * Ctrl-C stops the run and still prints (and writes) what was measured so far.
 */

import http from 'node:http';
import https from 'node:https';
import fs from 'node:fs';
import { parseArgs } from 'node:util';
import { performance } from 'node:perf_hooks';
import * as st from './stats.mjs';

const USAGE = `Usage: node test/perf/result-fetch.mjs [options] <pk> [<pk> ...]

  --host URL            Server to test (default: $API_BASE_URL or http://localhost:8386)
  --pks-file FILE       Read pks from FILE as well: one per line, # starts a comment
  -c, --concurrency L   Concurrent requests per stage, comma separated (default: 1)
  -n, --requests N      Measured requests per stage (default: 100, or unlimited with --duration)
  -d, --duration T      Measured window per stage, e.g. 90s, 5m. With -n, whichever comes first
      --warmup N        Completions discarded at the start of each stage (default: one per worker)
      --timeout T       Per-request timeout (default: 300s)
      --margin F        Target relative margin for the sample-size readout (default: 0.05)
      --path TEMPLATE   Request path; {pk} is replaced (default: /api/v1/query/{pk}/result)
  -H, --header 'K: V'   Extra request header; repeatable (an API key, a session cookie)
  -o, --out PREFIX      Write PREFIX_requests.csv (every request) and PREFIX_summary.json
      --seed N          Seed for the pk shuffle, to repeat a run's request order
      --no-probe        Skip the probe pass
  -h, --help            Show this help`;

const ERROR_BODY_BYTES = 2048;
const MESSAGE_CHARS = 200;
const PROGRESS_EVERY_MS = 500;
const PERCENTILES = [0.5, 0.9, 0.95, 0.99];
const MIN_INTERVAL_SAMPLES = 32; // below this stats.batch_count() gives no interval

class UsageError extends Error {}

function parse_cli(argv) {
  let parsed;
  try {
    parsed = parseArgs({
      args: argv,
      allowPositionals: true,
      options: {
        host: { type: 'string' },
        'pks-file': { type: 'string' },
        concurrency: { type: 'string', short: 'c', default: '1' },
        requests: { type: 'string', short: 'n' },
        duration: { type: 'string', short: 'd' },
        warmup: { type: 'string' },
        timeout: { type: 'string', default: '300s' },
        margin: { type: 'string', default: '0.05' },
        path: { type: 'string', default: '/api/v1/query/{pk}/result' },
        header: { type: 'string', short: 'H', multiple: true },
        out: { type: 'string', short: 'o' },
        seed: { type: 'string' },
        'no-probe': { type: 'boolean', default: false },
        help: { type: 'boolean', short: 'h', default: false }
      }
    });
  } catch (err) {
    throw new UsageError(err.message);
  }
  const { values, positionals } = parsed;
  if (values.help) return { help: true };

  const pks = [];
  const add_pks = (text) => {
    for (const pk of text.split(/[\s,]+/)) {
      if (pk && !pks.includes(pk)) pks.push(pk);
    }
  };
  positionals.forEach(add_pks);
  if (values['pks-file'] !== undefined) {
    let text;
    try {
      text = fs.readFileSync(values['pks-file'], 'utf8');
    } catch (err) {
      throw new UsageError(`--pks-file: ${err.message}`);
    }
    text.split('\n').forEach((line) => add_pks(line.replace(/#.*/, '')));
  }
  if (pks.length === 0) throw new UsageError('No pks given. Pass them as arguments or with --pks-file.');

  let host = (values.host ?? process.env.API_BASE_URL ?? 'http://localhost:8386').replace(/\/+$/, '');
  if (!/^https?:\/\//.test(host)) host = `http://${host}`;
  try {
    new URL(host);
  } catch {
    throw new UsageError(`--host: not a URL: ${host}`);
  }
  if (!values.path.includes('{pk}')) throw new UsageError('--path: the template must contain {pk}');

  const concurrency = values.concurrency.split(',').map((text) => positive_int(text, 'concurrency'));
  const duration_ms = values.duration === undefined ? null : duration(values.duration, 'duration');
  let requests = null;
  if (values.requests !== undefined) requests = positive_int(values.requests, 'requests');
  else if (duration_ms === null) requests = 100;

  const margin = Number(values.margin);
  if (!(margin > 0 && margin < 1)) throw new UsageError(`--margin: expected a fraction between 0 and 1, got: ${values.margin}`);

  const headers = {};
  for (const header of values.header ?? []) {
    const split = header.indexOf(':');
    if (split < 1) throw new UsageError(`--header: expected 'Name: value', got: ${header}`);
    headers[header.slice(0, split).trim()] = header.slice(split + 1).trim();
  }

  return {
    help: false,
    host: host,
    path: values.path,
    pks: pks,
    concurrency: concurrency,
    requests: requests,
    duration_ms: duration_ms,
    warmup: values.warmup === undefined ? null : non_negative_int(values.warmup, 'warmup'),
    timeout_ms: duration(values.timeout, 'timeout'),
    margin: margin,
    headers: headers,
    out: values.out ?? null,
    seed: values.seed === undefined ? (Date.now() >>> 0) : non_negative_int(values.seed, 'seed'),
    probe: !values['no-probe']
  };
}

function positive_int(text, flag) {
  const value = non_negative_int(text, flag);
  if (value === 0) throw new UsageError(`--${flag}: must be at least 1`);
  return value;
}

function non_negative_int(text, flag) {
  if (!/^\d+$/.test(String(text).trim())) throw new UsageError(`--${flag}: expected a whole number, got: ${text}`);
  return parseInt(text, 10);
}

function duration(text, flag) {
  const match = /^(\d+(?:\.\d+)?)(ms|s|m|h)?$/.exec(String(text).trim());
  if (!match) throw new UsageError(`--${flag}: expected a duration like 250ms, 90s or 5m, got: ${text}`);
  const ms = Number(match[1]) * { ms: 1, s: 1000, m: 60000, h: 3600000 }[match[2] ?? 's'];
  if (!(ms > 0)) throw new UsageError(`--${flag}: must be greater than zero`);
  return ms;
}

// Small seeded generator (mulberry32) so --seed reproduces a run's request order.
function make_rng(seed) {
  let state = seed >>> 0;
  return function () {
    state = (state + 0x6D2B79F5) >>> 0;
    let t = state;
    t = Math.imul(t ^ (t >>> 15), t | 1);
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

/* Hands out pks in shuffled passes over the whole list, shared by all workers. Every pk is
 * fetched equally often (to within one pass) and the order is random, so no pk is tied to one
 * worker or to one moment in the stage. */
class Deck {
  constructor(items, rng) {
    this.items = [...items];
    this.rng = rng;
    this.next_index = this.items.length;
  }

  next() {
    if (this.next_index >= this.items.length) {
      for (let i = this.items.length - 1; i > 0; i--) {
        const j = Math.floor(this.rng() * (i + 1));
        [this.items[i], this.items[j]] = [this.items[j], this.items[i]];
      }
      this.next_index = 0;
    }
    return this.items[this.next_index++];
  }
}

/* One GET, timed. Always resolves. `ttfb_ms` is the time to the response headers, which for this
 * endpoint is the time the server spent producing the answer; the rest of `total_ms` is the body
 * arriving (which also waits on the server whenever it is busy with another request, so that
 * share grows with concurrency). The body is counted but not kept, unless asked for or the status is an error (then
 * only its head is kept, as the message). node:http rather than fetch: no hidden client timeouts,
 * and the connection pool is exactly the stage's concurrency. */
function request_once(url, { agent, headers, timeout_ms, keep_body }) {
  return new Promise((resolve) => {
    const lib = url.protocol === 'https:' ? https : http;
    const started = performance.now();
    const chunks = [];
    let kept = 0;
    let ttfb_ms = null;
    let bytes = 0;
    let status = 0;
    let timed_out = false;
    let settled = false;

    function settle(error) {
      if (settled) return;
      settled = true;
      clearTimeout(timer);
      const ended = performance.now();
      resolve({
        started: started,
        ended: ended,
        ttfb_ms: ttfb_ms,
        total_ms: ended - started,
        status: status,
        bytes: bytes,
        error: timed_out ? 'timeout' : error,
        body: Buffer.concat(chunks)
      });
    }

    const req = lib.get(url, { agent: agent, headers: headers }, (res) => {
      status = res.statusCode;
      ttfb_ms = performance.now() - started;
      res.on('data', (chunk) => {
        bytes += chunk.length;
        if (keep_body || (status !== 200 && kept < ERROR_BODY_BYTES)) {
          chunks.push(chunk);
          kept += chunk.length;
        }
      });
      res.on('end', () => settle(res.complete ? null : 'incomplete_response'));
      res.on('error', (err) => settle(err.code || err.name || 'response_error'));
      res.on('close', () => settle(res.complete ? null : 'connection_closed'));
    });
    req.on('error', (err) => settle(err.code || err.name || 'request_error'));
    const timer = setTimeout(() => {
      timed_out = true;
      req.destroy();
    }, timeout_ms);
  });
}

function make_record(response, fields) {
  const ok = response.error === null && response.status === 200;
  let message = null;
  if (!ok && response.body.length > 0) {
    message = response.body.toString('utf8').replace(/\s+/g, ' ').trim().slice(0, MESSAGE_CHARS);
  }
  return {
    ...fields,
    started: response.started,
    ended: response.ended,
    ttfb_ms: response.ttfb_ms,
    total_ms: response.total_ms,
    status: response.status,
    bytes: response.bytes,
    ok: ok,
    error: ok ? null : (response.error ?? `http_${response.status}`),
    message: message
  };
}

async function run_probe(ctx) {
  const lib = ctx.base.protocol === 'https:' ? https : http;
  const agent = new lib.Agent({ keepAlive: true, maxSockets: 1 });
  ctx.abort_active = () => agent.destroy();
  const rows = [];
  for (const pk of ctx.config.pks) {
    if (ctx.interrupted) break;
    ctx.progress(`probe ${rows.length + 1}/${ctx.config.pks.length}  ${pk}`);
    const response = await request_once(ctx.url_for(pk), {
      agent: agent, headers: ctx.config.headers, timeout_ms: ctx.config.timeout_ms, keep_body: true
    });
    if (ctx.interrupted) break;
    const record = make_record(response, { stage: 0, concurrency: 1, worker: 1, phase: 'probe', pk: pk });
    ctx.sink(record);
    const row = {
      pk: pk, ok: record.ok, status: record.status, error: record.error, message: record.message,
      ttfb_ms: record.ttfb_ms, total_ms: record.total_ms, bytes: record.bytes,
      query_status: null, results: null
    };
    if (record.ok) {
      try {
        const parsed = JSON.parse(response.body.toString('utf8'));
        row.query_status = typeof parsed?.status === 'string' ? parsed.status : null;
        row.results = Array.isArray(parsed?.data?.results) ? parsed.data.results.length : null;
      } catch {
        row.error = 'unparseable_body';
        row.ok = false;
      }
    }
    rows.push(row);
  }
  agent.destroy();
  ctx.abort_active = null;
  ctx.progress(null);
  return rows;
}

async function run_stage(ctx, index, concurrency) {
  const config = ctx.config;
  const lib = ctx.base.protocol === 'https:' ? https : http;
  const agent = new lib.Agent({ keepAlive: true, maxSockets: concurrency });
  const stage = {
    index: index,
    concurrency: concurrency,
    records: [],
    t0: null,   // the measured window opens when the warm-up completions are in
    t1: null,   // and closes on the last measured completion, or when --duration runs out
    closed: false,
    warmup_total: config.warmup ?? concurrency,
    warmup_left: config.warmup ?? concurrency,
    measured: 0,
    in_flight: 0
  };
  let duration_timer = null;

  function open_window(now) {
    stage.t0 = now;
    if (config.duration_ms !== null) {
      duration_timer = setTimeout(() => close_window(performance.now()), config.duration_ms);
    }
  }
  function close_window(now) {
    if (stage.closed) return;
    stage.closed = true;
    stage.t1 = now;
    clearTimeout(duration_timer);
  }

  ctx.abort_active = () => {
    close_window(performance.now());
    agent.destroy();
  };
  const started = performance.now();
  if (stage.warmup_left === 0) open_window(started);

  const ticker = setInterval(() => {
    const target = config.requests === null ? '' : `/${config.requests}`;
    const phase = stage.closed
      ? `draining ${stage.in_flight} in flight`
      : (stage.t0 === null
        ? `warm-up ${stage.warmup_total - stage.warmup_left}/${stage.warmup_total}`
        : `measured ${stage.measured}${target}`);
    ctx.progress(`stage ${index}/${config.concurrency.length}  ${concurrency} concurrent  ${phase}  `
      + `elapsed ${fmt_ms(performance.now() - started)}`);
  }, PROGRESS_EVERY_MS);

  async function worker(id) {
    while (!stage.closed) {
      const pk = ctx.deck.next();
      stage.in_flight += 1;
      const response = await request_once(ctx.url_for(pk), {
        agent: agent, headers: config.headers, timeout_ms: config.timeout_ms, keep_body: false
      });
      stage.in_flight -= 1;
      const record = make_record(response, { stage: index, concurrency: concurrency, worker: id, phase: null, pk: pk });
      if (ctx.interrupted) {
        record.phase = 'aborted';
      } else if (stage.closed) {
        record.phase = 'drain';
      } else if (stage.warmup_left > 0) {
        record.phase = 'warmup';
        stage.warmup_left -= 1;
        if (stage.warmup_left === 0) open_window(response.ended);
      } else {
        record.phase = 'measured';
        stage.measured += 1;
        if (config.requests !== null && stage.measured >= config.requests) close_window(response.ended);
      }
      stage.records.push(record);
      ctx.sink(record);
    }
  }

  await Promise.all(Array.from({ length: concurrency }, (_, i) => worker(i + 1)));
  clearInterval(ticker);
  clearTimeout(duration_timer);
  agent.destroy();
  ctx.abort_active = null;
  ctx.progress(null);
  if (stage.t1 === null) stage.t1 = performance.now();
  return stage;
}

// Averages of `batches` consecutive, near-equal runs of the values (given in completion order).
function consecutive_batch_means(values, batches) {
  const out = [];
  for (let i = 0; i < batches; i++) {
    const lo = Math.floor(i * values.length / batches);
    const hi = Math.floor((i + 1) * values.length / batches);
    out.push(st.mean(values.slice(lo, hi)));
  }
  return out;
}

function describe(values_in_completion_order) {
  const values = values_in_completion_order;
  const n = values.length;
  const sorted = [...values].sort((a, b) => a - b);
  const avg = st.mean(values);
  const sd = n > 1 ? st.stddev(values) : null;
  const batches = st.batch_count(n);
  const ci = batches ? st.batch_means_ci(consecutive_batch_means(values, batches)) : null;
  const percentiles = {};
  for (const p of PERCENTILES) {
    percentiles[`p${Math.round(p * 100)}`] = { value: st.quantile(sorted, p), ci: st.quantile_ci(sorted, p) };
  }
  return {
    n: n,
    mean: avg,
    mean_ci: ci === null ? null : { lo: ci.lo, hi: ci.hi, relative: ci.relative },
    sd: sd,
    cv: sd === null || avg === 0 ? null : sd / avg,
    min: sorted[0],
    max: sorted[n - 1],
    ...percentiles
  };
}

function summarize_stage(stage, ctx) {
  const counts = { warmup: 0, measured: 0, drain: 0, aborted: 0 };
  for (const record of stage.records) counts[record.phase] += 1;
  const measured = stage.records.filter((record) => record.phase === 'measured');
  const ok = measured.filter((record) => record.ok).sort((a, b) => a.ended - b.ended);
  const failed = measured.filter((record) => !record.ok);
  const window_ms = stage.t0 === null ? 0 : stage.t1 - stage.t0;

  const errors = [];
  for (const record of failed) {
    let entry = errors.find((e) => e.kind === record.error);
    if (entry === undefined) {
      entry = { kind: record.error, count: 0, pks: [], example: record.message };
      errors.push(entry);
    }
    entry.count += 1;
    if (!entry.pks.includes(record.pk)) entry.pks.push(record.pk);
  }
  errors.sort((a, b) => b.count - a.count);

  const summary = {
    stage: stage.index,
    concurrency: stage.concurrency,
    window_s: window_ms / 1000,
    requests: { ...counts, ok: ok.length, failed: failed.length },
    error_rate: measured.length === 0 ? null : {
      value: failed.length / measured.length, ...st.wilson_ci(failed.length, measured.length)
    },
    errors: errors,
    throughput: null,
    latency_ms: null,
    first_byte_ms: null,
    bytes: null,
    in_flight: null,
    by_pk: [],
    between_pk_variance_share: null,
    sample_size: null
  };
  const n = ok.length;
  if (n === 0 || window_ms <= 0) return summary;

  // Throughput: successes per second over the window, with an interval from the spread of the
  // rate across equal time slices of it.
  const rps = n / (window_ms / 1000);
  const batches = st.batch_count(n);
  let rps_ci = null;
  if (batches) {
    const slice_ms = window_ms / batches;
    const slice_counts = new Array(batches).fill(0);
    for (const record of ok) {
      slice_counts[Math.min(batches - 1, Math.floor((record.ended - stage.t0) / slice_ms))] += 1;
    }
    const ci = st.batch_means_ci(slice_counts.map((count) => count / (slice_ms / 1000)));
    rps_ci = { lo: ci.lo, hi: ci.hi, relative: ci.relative, batches: ci.batches };
  }
  summary.throughput = { rps: rps, ci: rps_ci };
  summary.latency_ms = describe(ok.map((record) => record.total_ms));
  summary.first_byte_ms = { mean: st.mean(ok.map((record) => record.ttfb_ms)) };
  summary.bytes = { mean: st.mean(ok.map((record) => record.bytes)) };
  // Requests in flight on average: the time every measured request spent, over the window
  // (Little's law; failures occupy a worker too). Should sit at the stage's concurrency; well
  // below it means the client, not the server, was the limit.
  summary.in_flight = st.mean(measured.map((record) => record.total_ms)) * measured.length / window_ms;

  const groups = [];
  for (const pk of ctx.pks) {
    const pk_ok = ok.filter((record) => record.pk === pk);
    const values = pk_ok.map((record) => record.total_ms);
    const sorted = [...values].sort((a, b) => a - b);
    if (values.length > 0) groups.push(values);
    summary.by_pk.push({
      pk: pk,
      n: values.length,
      failed: failed.filter((record) => record.pk === pk).length,
      mean_ms: values.length > 0 ? st.mean(values) : null,
      sd_ms: values.length > 1 ? st.stddev(values) : null,
      p50_ms: values.length > 0 ? st.quantile(sorted, 0.5) : null,
      max_ms: values.length > 0 ? sorted[sorted.length - 1] : null,
      mean_bytes: values.length > 0 ? st.mean(pk_ok.map((record) => record.bytes)) : null
    });
  }
  if (groups.length > 1) {
    const share = st.eta_squared(groups);
    summary.between_pk_variance_share = Number.isNaN(share) ? null : share;
  }

  const target = ctx.config.margin;
  if (rps_ci !== null && Number.isFinite(rps_ci.relative)) {
    summary.sample_size = {
      target_margin: target, achieved_margin: rps_ci.relative, basis: 'batch_means',
      needed: st.samples_for_margin(n, rps_ci.relative, target)
    };
  } else if (summary.latency_ms.cv !== null) {
    summary.sample_size = {
      target_margin: target, achieved_margin: null, basis: 'independent_samples',
      // Never fewer than it takes to compute an interval at all.
      needed: Math.max(MIN_INTERVAL_SAMPLES, st.samples_for_margin_iid(summary.latency_ms.cv, target))
    };
  }
  return summary;
}

// ---------------------------------------------------------------------------------------------
// Output

function fmt_ms(ms) {
  if (ms === null || ms === undefined || !Number.isFinite(ms)) return 'n/a';
  if (ms < 1000) return `${ms.toFixed(ms < 10 ? 1 : 0)} ms`;
  if (ms < 60000) return `${(ms / 1000).toFixed(2)} s`;
  const minutes = Math.floor(ms / 60000);
  return `${minutes}m ${String(Math.floor((ms - minutes * 60000) / 1000)).padStart(2, '0')}s`;
}

function fmt_bytes(bytes) {
  if (bytes === null || bytes === undefined || !Number.isFinite(bytes)) return 'n/a';
  if (bytes < 1000) return `${bytes.toFixed(0)} B`;
  if (bytes < 1e6) return `${(bytes / 1e3).toFixed(1)} kB`;
  return `${(bytes / 1e6).toFixed(1)} MB`;
}

function fmt_rate(rps) {
  if (!Number.isFinite(rps)) return 'n/a';
  return rps >= 100 ? rps.toFixed(0) : rps.toPrecision(3);
}

function fmt_pct(fraction, digits = 1) {
  return Number.isFinite(fraction) ? `${(fraction * 100).toFixed(digits)}%` : 'n/a';
}

function fmt_percentile(name, entry) {
  const lo = entry.ci.lo === null ? 'below min' : fmt_ms(entry.ci.lo);
  const hi = entry.ci.hi === null ? 'beyond max' : fmt_ms(entry.ci.hi);
  return `${name} ${fmt_ms(entry.value)} [${lo}, ${hi}]`;
}

// Rows of strings as an aligned table. `right` lists the columns to right-align.
function table(rows, right = []) {
  const widths = rows[0].map((_, col) => Math.max(...rows.map((row) => row[col].length)));
  return rows.map((row) => row.map((cell, col) => {
    return right.includes(col) ? cell.padStart(widths[col]) : cell.padEnd(widths[col]);
  }).join('  ').trimEnd());
}

function print_probe(rows, out) {
  out('Probe (one request per pk, one at a time)');
  const lines = [['pk', 'status', 'results', 'size', 'first byte', 'total']];
  for (const row of rows) {
    lines.push([
      row.pk,
      row.ok ? (row.query_status ?? String(row.status)) : `FAILED ${row.error}`,
      row.results === null ? 'n/a' : String(row.results),
      fmt_bytes(row.bytes),
      fmt_ms(row.ttfb_ms),
      fmt_ms(row.total_ms)
    ]);
  }
  table(lines, [2, 3, 4, 5]).forEach((line) => out(`  ${line}`));
  for (const row of rows) {
    if (!row.ok) {
      out(`  ! ${row.pk} failed (${row.error}${row.message ? `: ${row.message}` : ''}) and is left out of the run.`);
    } else if (row.results === 0) {
      out(`  ! ${row.pk} returned no results. It stays in the run, but check the pk: a server can answer`);
      out('    an unknown pk this way, and then the run measures the empty path for it.');
    } else if (row.query_status !== null && row.query_status !== 'complete') {
      out(`  ! ${row.pk} is "${row.query_status}", not complete: its results can change during the run.`);
    }
  }
  out('');
}

function print_stage(summary, ctx, out) {
  const config = ctx.config;
  const r = summary.requests;
  out(`Stage ${summary.stage} of ${config.concurrency.length}: ${summary.concurrency} concurrent`);
  const extras = [`${r.warmup} warm-up discarded`];
  if (r.drain > 0) extras.push(`${r.drain} finished after the window`);
  if (r.aborted > 0) extras.push(`${r.aborted} aborted`);
  out(`  requests     ${r.measured} measured in ${fmt_ms(summary.window_s * 1000)} (${extras.join(', ')})`);
  if (summary.error_rate !== null) {
    const e = summary.error_rate;
    out(`  failed       ${r.failed} of ${r.measured} (${fmt_pct(e.value)}, 95% CI ${fmt_pct(e.lo)} to ${fmt_pct(e.hi)})`);
  }
  for (const error of summary.errors) {
    out(`               ${error.kind} x${error.count} on ${error.pks.length} pk(s)${error.example ? `: ${error.example}` : ''}`);
  }
  if (summary.throughput === null) {
    out('  No successful request completed inside the measured window, so there is nothing to report.');
    out('');
    return;
  }

  const t = summary.throughput;
  const per_minute = t.rps < 1 ? ` (${fmt_rate(t.rps * 60)}/min)` : '';
  if (t.ci !== null) {
    out(`  throughput   ${fmt_rate(t.rps)} req/s${per_minute}, 95% CI ${fmt_rate(t.ci.lo)} to ${fmt_rate(t.ci.hi)} `
      + `(±${fmt_pct(t.ci.relative)})`);
  } else {
    out(`  throughput   ${fmt_rate(t.rps)} req/s${per_minute}; too few requests for an interval (needs ${MIN_INTERVAL_SAMPLES})`);
  }
  const size = summary.sample_size;
  if (size !== null) {
    const target = `±${fmt_pct(size.target_margin, 0)}`;
    if (size.basis === 'batch_means') {
      if (size.achieved_margin <= size.target_margin) {
        out(`               meets the ${target} target`);
      } else {
        out(`               ${target} needs about ${size.needed} measured requests at this concurrency `
          + `(${(size.needed / r.ok).toFixed(1)}x this run)`);
      }
    } else {
      out(`               ${target} needs about ${size.needed} requests, going by the spread so far `
        + '(assumes independent requests)');
    }
  }

  const l = summary.latency_ms;
  const mean_ci = l.mean_ci === null ? '' : `, 95% CI ${fmt_ms(l.mean_ci.lo)} to ${fmt_ms(l.mean_ci.hi)}`;
  const spread = l.sd === null ? '' : `; sd ${fmt_ms(l.sd)}; CV ${l.cv === null ? 'n/a' : l.cv.toFixed(2)}`;
  out(`  latency      mean ${fmt_ms(l.mean)}${mean_ci}${spread}`);
  out(`               ${fmt_percentile('p50', l.p50)}   ${fmt_percentile('p90', l.p90)}`);
  out(`               ${fmt_percentile('p95', l.p95)}   ${fmt_percentile('p99', l.p99)}`);
  out(`               min ${fmt_ms(l.min)}   max ${fmt_ms(l.max)}`);
  const first = summary.first_byte_ms.mean;
  out(`  first byte   mean ${fmt_ms(first)} (${fmt_pct(first / l.mean, 0)} of the total); `
    + `body transfer mean ${fmt_ms(l.mean - first)}; size mean ${fmt_bytes(summary.bytes.mean)}`);
  out(`  in flight    ${summary.in_flight.toFixed(2)} of ${summary.concurrency} (time spent in requests / window)`);

  if (summary.by_pk.length > 1) {
    out('  by pk');
    const lines = [['pk', 'results', 'size', 'n', 'failed', 'mean', 'sd', 'p50', 'max']];
    for (const row of summary.by_pk) {
      const probe = ctx.probe_by_pk.get(row.pk);
      lines.push([
        row.pk,
        probe?.results === null || probe?.results === undefined ? 'n/a' : String(probe.results),
        fmt_bytes(row.mean_bytes ?? probe?.bytes ?? null),
        String(row.n), String(row.failed),
        fmt_ms(row.mean_ms), fmt_ms(row.sd_ms), fmt_ms(row.p50_ms), fmt_ms(row.max_ms)
      ]);
    }
    table(lines, [1, 2, 3, 4, 5, 6, 7, 8]).forEach((line) => out(`    ${line}`));
    if (summary.between_pk_variance_share !== null) {
      const share = summary.between_pk_variance_share;
      out(`  variance     ${fmt_pct(share, 0)} of the latency variance is between pks, `
        + `${fmt_pct(1 - share, 0)} between repeats of the same pk`);
    }
  }
  out('');
}

function print_overview(summaries, out) {
  const done = summaries.filter((summary) => summary.throughput !== null);
  if (done.length < 2) return;
  out('All stages');
  const lines = [['concurrent', 'measured', 'failed', 'req/s', '± 95%', 'mean', 'p50', 'p95', 'p99', 'in flight']];
  for (const s of done) {
    lines.push([
      String(s.concurrency), String(s.requests.measured), fmt_pct(s.error_rate.value),
      fmt_rate(s.throughput.rps), s.throughput.ci === null ? 'n/a' : fmt_pct(s.throughput.ci.relative),
      fmt_ms(s.latency_ms.mean), fmt_ms(s.latency_ms.p50.value), fmt_ms(s.latency_ms.p95.value),
      fmt_ms(s.latency_ms.p99.value), s.in_flight.toFixed(2)
    ]);
  }
  table(lines, [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]).forEach((line) => out(`  ${line}`));
  out('');
}

const CSV_COLUMNS = ['stage', 'concurrency', 'worker', 'phase', 'pk', 'start', 'ttfb_ms', 'total_ms',
  'status', 'bytes', 'ok', 'error', 'message'];

function csv_cell(value) {
  if (value === null || value === undefined) return '';
  const text = String(value);
  return /[",\n\r]/.test(text) ? `"${text.replace(/"/g, '""')}"` : text;
}

function csv_row(record) {
  return [
    record.stage, record.concurrency, record.worker, record.phase, record.pk,
    new Date(performance.timeOrigin + record.started).toISOString(),
    record.ttfb_ms === null ? null : record.ttfb_ms.toFixed(1), record.total_ms.toFixed(1),
    record.status, record.bytes, record.ok, record.error, record.message
  ].map(csv_cell).join(',') + '\n';
}

// ---------------------------------------------------------------------------------------------

async function main() {
  let config;
  try {
    config = parse_cli(process.argv.slice(2));
  } catch (err) {
    if (!(err instanceof UsageError)) throw err;
    console.error(`${err.message}\n\n${USAGE}`);
    return 1;
  }
  if (config.help) {
    console.log(USAGE);
    return 0;
  }

  const live = process.stderr.isTTY === true;
  let progress_shown = false;
  function progress(text) {
    if (!live) return;
    if (progress_shown) process.stderr.write('\r\x1b[2K');
    progress_shown = text !== null;
    if (text !== null) process.stderr.write(text.slice(0, (process.stderr.columns ?? 100) - 1));
  }
  function out(line) {
    const pending = progress_shown;
    if (pending) progress(null);
    console.log(line);
  }

  let csv_fd = null;
  if (config.out !== null) {
    csv_fd = fs.openSync(`${config.out}_requests.csv`, 'w');
    fs.writeSync(csv_fd, CSV_COLUMNS.join(',') + '\n');
  }

  const base = new URL(config.host);
  const ctx = {
    config: config,
    base: base,
    pks: config.pks,
    deck: null,
    probe_by_pk: new Map(),
    interrupted: false,
    abort_active: null,
    progress: progress,
    url_for: (pk) => new URL(config.host + config.path.replace('{pk}', encodeURIComponent(pk))),
    // Each request is written as it lands, so an interrupted run keeps its rows.
    sink: (record) => { if (csv_fd !== null) fs.writeSync(csv_fd, csv_row(record)); }
  };

  process.on('SIGINT', () => {
    if (ctx.interrupted) process.exit(130);
    ctx.interrupted = true;
    out('\nInterrupted: stopping and reporting what was measured. Ctrl-C again to quit now.');
    if (ctx.abort_active !== null) ctx.abort_active();
  });

  const started_at = new Date().toISOString();
  const stop = [];
  if (config.requests !== null) stop.push(`${config.requests} measured requests`);
  if (config.duration_ms !== null) stop.push(fmt_ms(config.duration_ms));
  out(`Result fetch benchmark: ${config.host}${config.path}`);
  out(`  ${config.pks.length} pk(s); concurrency ${config.concurrency.join(', ')}; each stage runs for `
    + `${stop.join(' or ')}; timeout ${fmt_ms(config.timeout_ms)}; seed ${config.seed}`);
  out('');

  let probe_rows = [];
  if (config.probe) {
    probe_rows = await run_probe(ctx);
    if (probe_rows.length > 0) print_probe(probe_rows, out);
    for (const row of probe_rows) ctx.probe_by_pk.set(row.pk, row);
    const failed = new Set(probe_rows.filter((row) => !row.ok).map((row) => row.pk));
    ctx.pks = config.pks.filter((pk) => !failed.has(pk));
    if (ctx.pks.length === 0 && !ctx.interrupted) {
      out('No pk answered the probe, so there is nothing to benchmark.');
      if (csv_fd !== null) fs.closeSync(csv_fd);
      return 1;
    }
  }
  ctx.deck = new Deck(ctx.pks, make_rng(config.seed));

  const summaries = [];
  for (let i = 0; i < config.concurrency.length && !ctx.interrupted; i++) {
    const stage = await run_stage(ctx, i + 1, config.concurrency[i]);
    const summary = summarize_stage(stage, ctx);
    summaries.push(summary);
    print_stage(summary, ctx, out);
  }
  print_overview(summaries, out);

  if (config.out !== null) {
    fs.closeSync(csv_fd);
    const summary_path = `${config.out}_summary.json`;
    fs.writeFileSync(summary_path, JSON.stringify({
      started_at: started_at,
      interrupted: ctx.interrupted,
      config: {
        host: config.host, path: config.path, pks: config.pks, concurrency: config.concurrency,
        requests: config.requests, duration_s: config.duration_ms === null ? null : config.duration_ms / 1000,
        warmup: config.warmup, timeout_s: config.timeout_ms / 1000, margin: config.margin, seed: config.seed
      },
      probe: probe_rows,
      stages: summaries
    }, null, 2) + '\n');
    out(`Wrote ${config.out}_requests.csv and ${summary_path}`);
  }
  return ctx.interrupted ? 130 : 0;
}

process.exitCode = await main();
