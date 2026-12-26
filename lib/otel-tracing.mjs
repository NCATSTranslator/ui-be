// Helpers for creating OpenTelemetry spans. They do nothing when tracing is off.

import { context, propagation, SpanKind, SpanStatusCode, trace } from '@opentelemetry/api';

const tracer = trace.getTracer('translator-ui');

/* Run fn(span) inside a new span. An error marks the span as failed and is rethrown. */
export async function with_span(name, options, fn) {
  return tracer.startActiveSpan(name, options, async (span) => {
    try {
      return await fn(span);
    } catch (err) {
      span.setStatus({ code: SpanStatusCode.ERROR, message: err?.message });
      throw err;
    } finally {
      span.end();
    }
  });
}

/* Run fn(headers, span) inside a span for a call to another service.
 * The headers carry the trace and must be sent with the call. */
export async function with_client_span(name, attributes, fn) {
  return with_span(name, { kind: SpanKind.CLIENT, attributes }, (span) => {
    const headers = {};
    propagation.inject(context.active(), headers);
    return fn(headers, span);
  });
}

/* Wrap an Express handler in a span. A 5xx response marks the span as failed. */
export function traced_route(name, handler) {
  return (req, res, next) => with_span(name, { kind: SpanKind.SERVER }, async (span) => {
    await handler(req, res, next);
    span.setAttribute('http.response.status_code', res.statusCode);
    if (res.statusCode >= 500) span.setStatus({ code: SpanStatusCode.ERROR });
  });
}

/* Record a query's PK on the current span */
export function set_trace_pk(pk) {
  trace.getActiveSpan()?.setAttribute('pk', pk);
}
