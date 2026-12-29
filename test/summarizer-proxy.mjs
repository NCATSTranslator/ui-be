export { test_summarizer_proxy }

import * as ast from 'node:assert';
import * as http from 'node:http';
import { once } from 'node:events';
import { default as express } from 'express';
import { SummarizerAPIController, RESULT_SUMMARY_PATH, STREAM_FAILURE_EVENTS } from '../controllers/SummarizerAPIController.mjs';
import { ConfigAPIController } from '../controllers/ConfigAPIController.mjs';

const FRAMES = [
  'event: data\r\ndata: {"event": {"type": "text", "content": "one"}}\r\n\r\n',
  'event: data\r\ndata: {"event": {"type": "text", "content": "two"}}\r\n\r\n',
  'event: complete\r\ndata: {"complete": true}\r\n\r\n'
];
const PAYLOAD = JSON.stringify({ disease: 'MONDO:0005148', result: { 'drug name': 'Imatinib' } });

function make_proxy_server(summarizer_endpoint) {
  const app = express();
  app.use((req, _res, next) => {
    req.log = { info: () => {}, warn: () => {}, error: () => {} };
    next();
  });
  app.use(express.json({ verify: (req, _res, buf) => { req.rawBody = buf; } }));
  const controller = new SummarizerAPIController({ summarizer_endpoint: summarizer_endpoint });
  app.post(RESULT_SUMMARY_PATH, controller.stream_result_summary.bind(controller));
  return http.createServer(app);
}

function endpoint_at(port) {
  return { protocol: 'http', host: `127.0.0.1:${port}`, summary_uri: '/summary-streaming' };
}

function fake_summarizer(handler) {
  const seen = [];
  const server = http.createServer(async (req, res) => {
    const chunks = [];
    for await (const chunk of req) chunks.push(chunk);
    seen.push({
      method: req.method,
      url: req.url,
      content_type: req.headers['content-type'],
      body: Buffer.concat(chunks).toString()
    });
    handler(req, res);
  });
  return { server: server, seen: seen };
}

function start_stream(res) {
  res.writeHead(200, { 'Content-Type': 'text/event-stream; charset=utf-8' });
}

async function with_server(server, run) {
  server.listen(0, '127.0.0.1');
  await once(server, 'listening');
  try {
    return await run(server.address().port);
  } finally {
    server.closeAllConnections();
    await new Promise((resolve) => server.close(resolve));
  }
}

async function unused_port() {
  const server = http.createServer();
  server.listen(0, '127.0.0.1');
  await once(server, 'listening');
  const port = server.address().port;
  await new Promise((resolve) => server.close(resolve));
  return port;
}

function within(ms, promise, what) {
  let timer;
  const timeout = new Promise((_resolve, reject) => {
    timer = setTimeout(() => reject(new Error(`Timed out waiting for ${what}`)), ms);
  });
  return Promise.race([promise, timeout]).finally(() => clearTimeout(timer));
}

function post_summary(port, body = PAYLOAD, content_type = 'application/json', signal = undefined) {
  return fetch(`http://127.0.0.1:${port}${RESULT_SUMMARY_PATH}`, {
    method: 'POST',
    headers: { 'Content-Type': content_type, 'Accept': 'text/event-stream' },
    body: body,
    signal: signal
  });
}

// Mirror the ui-fe reader: parse each `data:` line, skip lines that do not parse
function parse_data_lines(text) {
  const payloads = [];
  for (const line of text.split('\n')) {
    if (!line.startsWith('data: ')) continue;
    try {
      payloads.push(JSON.parse(line.slice(6)));
    } catch {
      // Skip partial lines
    }
  }
  return payloads;
}

async function test_stream_is_relayed_unchanged() {
  const upstream = fake_summarizer(async (_req, res) => {
    start_stream(res);
    for (const frame of FRAMES) {
      res.write(frame);
      await new Promise((resolve) => setTimeout(resolve, 10));
    }
    res.end();
  });
  await with_server(upstream.server, async (upstream_port) => {
    await with_server(make_proxy_server(endpoint_at(upstream_port)), async (port) => {
      const res = await post_summary(port);
      ast.strictEqual(res.status, 200, 'a relayed stream must answer 200');
      ast.ok(res.headers.get('content-type').startsWith('text/event-stream'),
        `a relayed stream must be an event stream (got ${res.headers.get('content-type')})`);
      ast.strictEqual(res.headers.get('x-accel-buffering'), 'no', 'proxy buffering must be disabled');
      ast.strictEqual(await res.text(), FRAMES.join(''), 'events must arrive unchanged');
    });
  });
  ast.deepStrictEqual(upstream.seen, [{
    method: 'POST',
    url: '/summary-streaming',
    content_type: 'application/json',
    body: PAYLOAD
  }], 'the summarizer must receive the request body byte for byte');
}

async function test_unconfigured_endpoint_is_not_found() {
  await with_server(make_proxy_server(undefined), async (port) => {
    const res = await post_summary(port);
    ast.strictEqual(res.status, 404, `an unconfigured summarizer must answer 404 (got ${res.status})`);
  });
}

async function test_non_json_request_is_rejected() {
  const upstream = fake_summarizer((_req, res) => res.end());
  await with_server(upstream.server, async (upstream_port) => {
    await with_server(make_proxy_server(endpoint_at(upstream_port)), async (port) => {
      const res = await post_summary(port, 'plain text', 'text/plain');
      ast.strictEqual(res.status, 400, `a non-JSON request must answer 400 (got ${res.status})`);
    });
  });
  ast.strictEqual(upstream.seen.length, 0, 'a rejected request must not reach the summarizer');
}

async function test_unreachable_summarizer_is_bad_gateway() {
  const upstream_port = await unused_port();
  await with_server(make_proxy_server(endpoint_at(upstream_port)), async (port) => {
    const res = await post_summary(port);
    ast.strictEqual(res.status, 502, `an unreachable summarizer must answer 502 (got ${res.status})`);
    ast.strictEqual((await res.json()).status, 'error', 'a gateway error must use the API error envelope');
  });
}

async function test_summarizer_error_status_is_bad_gateway() {
  const upstream = fake_summarizer((_req, res) => {
    res.writeHead(422, { 'Content-Type': 'application/json' });
    res.end(JSON.stringify({ detail: 'unprocessable' }));
  });
  await with_server(upstream.server, async (upstream_port) => {
    await with_server(make_proxy_server(endpoint_at(upstream_port)), async (port) => {
      const res = await post_summary(port);
      ast.strictEqual(res.status, 502, `a summarizer error status must answer 502 (got ${res.status})`);
      ast.ok(!(await res.text()).includes('unprocessable'), 'the summarizer error body must not be relayed');
    });
  });
}

async function test_broken_stream_reports_failure_and_completes() {
  const partial = 'event: data\r\ndata: {"event": {"ty';
  const upstream = fake_summarizer((_req, res) => {
    start_stream(res);
    res.write(FRAMES[0]);
    res.write(partial);
    setTimeout(() => res.socket.destroy(), 20);
  });
  await with_server(upstream.server, async (upstream_port) => {
    await with_server(make_proxy_server(endpoint_at(upstream_port)), async (port) => {
      const res = await post_summary(port);
      ast.strictEqual(res.status, 200, 'a stream that breaks after it starts keeps its 200');
      const text = await res.text();
      ast.strictEqual(text, FRAMES[0] + partial + STREAM_FAILURE_EVENTS,
        'a broken stream must end with the failure events');
      const payloads = parse_data_lines(text);
      ast.deepStrictEqual(payloads.slice(-2), [
        { error: 'Summary stream ended unexpectedly' },
        { complete: true }
      ], 'a reader must see an error then completion');
      ast.strictEqual(payloads.length, 3, 'the partial line must not parse as an event');
    });
  });
}

async function test_client_disconnect_cancels_summarizer_request() {
  let upstream_closed;
  const closed = new Promise((resolve) => { upstream_closed = resolve; });
  const upstream = fake_summarizer((_req, res) => {
    res.on('close', upstream_closed);
    start_stream(res);
    res.write(FRAMES[0]);
  });
  await with_server(upstream.server, async (upstream_port) => {
    await with_server(make_proxy_server(endpoint_at(upstream_port)), async (port) => {
      const client_abort = new AbortController();
      const res = await post_summary(port, PAYLOAD, 'application/json', client_abort.signal);
      const reader = res.body.getReader();
      await reader.read();
      client_abort.abort();
      await within(2000, closed, 'the summarizer request to close');
    });
  });
}

function config_response(frontend_flag, summarizer_endpoint) {
  const controller = new ConfigAPIController({
    frontend: { cached_queries: [], include_summarization: frontend_flag },
    auth: { social_providers: {} },
    summarizer_endpoint: summarizer_endpoint
  });
  let body = null;
  const res = { status: () => res, json: (payload) => { body = payload; return res; } };
  controller.getConfig({}, res, null);
  return body;
}

function test_config_requires_endpoint_for_summarization() {
  const ep = endpoint_at(8000);
  ast.strictEqual(config_response(true, ep).include_summarization, true,
    'summarization must be on with the flag and an endpoint');
  ast.strictEqual(config_response(true, undefined).include_summarization, false,
    'summarization must be off without an endpoint');
  ast.strictEqual(config_response(false, ep).include_summarization, false,
    'summarization must be off without the flag');
}

function test_config_advertises_endpoint_only_when_configured() {
  ast.deepStrictEqual(config_response(true, endpoint_at(8000)).summarizer, { endpoint: RESULT_SUMMARY_PATH },
    'the config must advertise the summary route when a summarizer is configured');
  const unconfigured = JSON.parse(JSON.stringify(config_response(true, undefined)));
  ast.ok(!Object.hasOwn(unconfigured, 'summarizer'),
    'the config must omit the summary route when no summarizer is configured');
}

async function test_summarizer_proxy() {
  console.log('START MODULE TEST SummarizerAPIController.mjs');
  await test_stream_is_relayed_unchanged();
  await test_unconfigured_endpoint_is_not_found();
  await test_non_json_request_is_rejected();
  await test_unreachable_summarizer_is_bad_gateway();
  await test_summarizer_error_status_is_bad_gateway();
  await test_broken_stream_reports_failure_and_completes();
  await test_client_disconnect_cancels_summarizer_request();
  test_config_requires_endpoint_for_summarization();
  test_config_advertises_endpoint_only_when_configured();
  console.log('END MODULE TEST SummarizerAPIController.mjs');
}
