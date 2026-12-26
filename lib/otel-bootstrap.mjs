// OpenTelemetry tracing. Load before any code that creates spans.
//
// OTEL_TRACES_EXPORTER                otlp | console. Tracing is off when unset or none
// OTEL_EXPORTER_OTLP_TRACES_ENDPOINT  full URL, e.g. http://localhost:4318/v1/traces

import { diag, DiagLogLevel } from '@opentelemetry/api';
import { W3CTraceContextPropagator } from '@opentelemetry/core';
import { envDetector, hostDetector, resourceFromAttributes } from '@opentelemetry/resources';
import { NodeSDK } from '@opentelemetry/sdk-node';
import { logger } from './logger.mjs';

function startTracing() {
  diag.setLogger(logger, { logLevel: DiagLogLevel.WARN });
  const sdk = new NodeSDK({
    resource: resourceFromAttributes({ 'service.name': 'translator-ui' }),
    resourceDetectors: [envDetector, hostDetector],
    textMapPropagator: new W3CTraceContextPropagator(),
    metricReaders: [],
    logRecordProcessors: []
  });
  sdk.start();

  // Flush spans before exiting, for at most 5 seconds
  for (const signal of ['SIGTERM', 'SIGINT']) {
    process.once(signal, () => {
      setTimeout(() => process.exit(0), 5000);
      sdk.shutdown().finally(() => process.exit(0));
    });
  }
  logger.info('Tracing enabled');
}

if (!['', 'none'].includes(process.env.OTEL_TRACES_EXPORTER ?? '')) {
  try {
    startTracing();
  } catch (err) {
    logger.error(err, 'Failed to start tracing: continuing without it');
  }
}
