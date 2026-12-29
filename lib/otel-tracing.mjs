// Helpers for creating OpenTelemetry spans. They do nothing when tracing is off.

import { context, propagation, SpanKind, SpanStatusCode, trace, TraceFlags } from '@opentelemetry/api';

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

/* Get the caller's trace from the request, unless it isn't being recorded */
function incoming_context(req) {
  const incoming = propagation.extract(context.active(), req.headers);
  const flags = trace.getSpanContext(incoming)?.traceFlags ?? TraceFlags.NONE;
  return flags & TraceFlags.SAMPLED ? incoming : context.active();
}

/* Name a request by its method and route pattern, e.g. "GET /query/:qid/result" */
function route_name(req) {
  return `${req.method} ${req.route.path}`;
}

/* Wrap an Express handler in a span named after its route. A 5xx response marks the span as failed.
 * Starts a new trace unless continue_trace is set and the caller sent one. */
export function traced_route(handler, { continue_trace = false } = {}) {
  return (req, res, next) => {
    const parent = continue_trace ? incoming_context(req) : context.active();
    const attributes = { 'http.request.method': req.method, 'http.route': req.route.path };
    return context.with(parent, () => with_span(route_name(req), { kind: SpanKind.SERVER, attributes }, async (span) => {
      await handler(req, res, next);
      span.setAttribute('http.response.status_code', res.statusCode);
      if (res.statusCode >= 500) span.setStatus({ code: SpanStatusCode.ERROR });
    }));
  };
}

/* Add a detail to the name of the current route's span. Call it outside any nested span. */
export function set_route_detail(req, detail) {
  trace.getActiveSpan()?.updateName(`${route_name(req)} (${detail})`);
}

/* Record attributes on the current span, skipping empty ones */
export function set_trace_attributes(attributes) {
  const present = Object.entries(attributes).filter(([_key, value]) => value != null);
  trace.getActiveSpan()?.setAttributes(Object.fromEntries(present));
}
