'use strict';

export { ConfigAPIController };

import { RESULT_SUMMARY_PATH } from './SummarizerAPIController.mjs';

class ConfigAPIController {
  constructor(config) {
    this.config = config;
  }

  getConfig(req, res, next) {
    return res.status(200).json({
      gaID: this.config.google_analytics_id,
      cached_queries: this.config.frontend.cached_queries.filter(e => e.allow_outbound),
      name_resolver: this.config.frontend.name_resolver,
      publication_metadata: this.config.frontend.publication_metadata,
      summarizer: this.config.summarizer_endpoint ? { endpoint: RESULT_SUMMARY_PATH } : undefined,
      social_providers: this.config.auth.social_providers,
      include_pathfinder: this.config.frontend.include_pathfinder,
      include_summarization: !!(this.config.frontend.include_summarization && this.config.summarizer_endpoint),
      include_query_status_polling: this.config.frontend.include_query_status_polling,
      include_projects: this.config.frontend.include_projects,
      include_hashed_parameters: this.config.frontend.include_hashed_parameters,
      include_lookup: this.config.frontend.include_lookup,
      include_canvas: this.config.frontend.include_canvas,
      show_novelty_boost: this.config.frontend.show_novelty_boost
    });
  }
}
