'use strict';

import { trace, SpanStatusCode } from '@opentelemetry/api';

export { ConfigAPIController };

const tracer = trace.getTracer('config');

class ConfigAPIController {
  constructor(config) {
    this.config = config;
  }

  getConfig(req, res, next) {
    return tracer.startActiveSpan('ConfigAPIController.getConfig', (span) => {
      try {
        return res.status(200).json({
          gaID: this.config.google_analytics_id,
          cached_queries: this.config.frontend.cached_queries.filter(e => e.allow_outbound),
          name_resolver: this.config.frontend.name_resolver,
          social_providers: this.config.auth.social_providers,
          include_pathfinder: this.config.frontend.include_pathfinder,
          include_summarization: this.config.frontend.include_summarization,
          include_query_status_polling: this.config.frontend.include_query_status_polling,
          include_projects: this.config.frontend.include_projects,
          include_hashed_parameters: this.config.frontend.include_hashed_parameters,
          show_novelty_boost: this.config.frontend.show_novelty_boost
        });
      } catch (err) {
        span.recordException(err);
        span.setStatus({ code: SpanStatusCode.ERROR, message: err.message });
        throw err;
      } finally {
        span.end();
      }
    });
  }
}
