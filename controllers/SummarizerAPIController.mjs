'use strict';
export { SummarizerAPIController, RESULT_SUMMARY_PATH, STREAM_FAILURE_EVENTS };

import { once } from 'node:events';
import { Readable } from 'node:stream';
import * as cmn from '../lib/common.mjs';
import * as wutil from '../lib/webutils.mjs';

const RESULT_SUMMARY_PATH = '/api/v1/summarizer/result';

const SSE_HEADERS = Object.freeze({
  'Content-Type': 'text/event-stream; charset=utf-8',
  'Cache-Control': 'no-cache',
  'X-Accel-Buffering': 'no'
});

// Terminate any partial line, then report the failure and end the stream
const STREAM_FAILURE_EVENTS = '\ndata: {"error": "Summary stream ended unexpectedly"}\n\n'
  + 'data: {"complete": true}\n\n';

/** Relays summary requests to the trapi-summarizer service and streams its events back. */
class SummarizerAPIController {
  constructor(config) {
    const ep = config.summarizer_endpoint;
    this.summary_url = ep ? `${ep.protocol}://${ep.host}${ep.summary_uri}` : null;
  }

  async stream_result_summary(req, res, _next) {
    if (!this.summary_url) {
      return wutil.send_error(res, cmn.HTTP_CODE.NOT_FOUND, 'Summarization is not configured');
    }
    if (!req.rawBody) {
      return wutil.send_error(res, cmn.HTTP_CODE.BAD_REQUEST, 'Malformed request');
    }

    // Cancel the upstream request when the response closes
    const upstream_abort = new AbortController();
    res.on('close', () => upstream_abort.abort());

    let upstream;
    try {
      upstream = await fetch(this.summary_url, {
        method: 'POST',
        headers: { 'Content-Type': 'application/json', 'Accept': 'text/event-stream' },
        body: req.rawBody,
        signal: upstream_abort.signal
      });
    } catch (err) {
      if (upstream_abort.signal.aborted) return;
      req.log.error({ ltype: 'summarizer-request', err: err }, 'Summarizer unreachable');
      return wutil.send_error(res, cmn.HTTP_CODE.BAD_GATEWAY, 'Summarizer unavailable');
    }
    if (!upstream.ok || !upstream.body) {
      req.log.error({ ltype: 'summarizer-request', status: upstream.status }, 'Summarizer rejected request');
      return wutil.send_error(res, cmn.HTTP_CODE.BAD_GATEWAY, 'Summarizer error');
    }

    // Relay the event stream
    res.status(cmn.HTTP_CODE.SUCCESS).set(SSE_HEADERS).flushHeaders();
    try {
      for await (const chunk of Readable.fromWeb(upstream.body)) {
        if (!res.write(chunk)) await once(res, 'drain', { signal: upstream_abort.signal });
      }
    } catch (err) {
      if (upstream_abort.signal.aborted) return;
      req.log.error({ ltype: 'summarizer-request', err: err }, 'Summarizer stream failed');
      res.write(STREAM_FAILURE_EVENTS);
    }
    res.end();
  }
}
