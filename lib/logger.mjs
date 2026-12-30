'use strict';

import { default as pino } from 'pino';
import { OnceRegistry } from './OnceRegistry.mjs';

export const logger = pino({
  level: 'info',
  redact: ['secrets'] // For the config object
}, pino.destination({ sync: true }));

const _MAX_WARN_ONCE_KEYS = 100;
const _MAX_WARN_ONCE_VALUE_LENGTH = 100;
const _warned = new OnceRegistry(_MAX_WARN_ONCE_KEYS);

export function warn_once(event, value) {
  const short_value = String(value).slice(0, _MAX_WARN_ONCE_VALUE_LENGTH);
  if (!_warned.claim(`${event} ${short_value}`)) return;
  logger.warn({ value: short_value }, event);
  if (_warned.is_full()) {
    logger.warn({ max_keys: _MAX_WARN_ONCE_KEYS }, 'warn_once_limit_reached');
  }
}
