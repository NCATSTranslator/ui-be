'use strict';
export {
  send_error,
  send_internal_server_error,
  log_internal_server_error,
  parse_int_param,
  parse_uuid_param,
  set_session_cookie,
  inject_query_params,
  request_to_user_id,
  request_to_header
};

import { logger } from "./logger.mjs";
import * as cmn from "./common.mjs";
import { validate as uuid_validate } from "uuid";

function send_error(res, error_code, trace) {
  const level = error_code >= cmn.HTTP_CODE.INTERNAL_ERROR ? 'error' : 'warn';
  logger[level]({ status: error_code, reason: trace }, 'error_response');
  _send_error_response(res, error_code, trace);
}

function send_internal_server_error(res, trace=null) {
  _send_error_response(res, cmn.HTTP_CODE.INTERNAL_ERROR, trace);
}

function log_internal_server_error(req, err, context = {}) {
  req.log.error({ ...context, err: err }, 'internal_server_error');
}

function parse_int_param(field) {
  return _parse_param(field, (value) => {
    const parsed = parseInt(value, 10);
    return Number.isInteger(parsed) ? parsed : undefined;
  });
}

function parse_uuid_param(field) {
  return _parse_param(field, (value) => uuid_validate(value) ? value : undefined);
}

function _send_error_response(res, error_code, trace) {
  const response = {
    'status': 'error',
    'data': trace
  }
  res.status(error_code).json(response);
}

function _parse_param(field, convert) {
  return (req, res, next, value) => {
    const parsed = convert(value);
    if (parsed === undefined) {
      return send_error(res, cmn.HTTP_CODE.BAD_REQUEST, `Invalid ${field}: ${value}`);
    }
    req[field] = parsed;
    return next();
  };
}

function set_session_cookie(res, cookie_config, cookie_val, cookie_path, max_age_sec) {
  res.cookie(cookie_config.name, cookie_val, {
    maxAge: max_age_sec * 1000,
    path: cookie_path,
    httpOnly: cookie_config.http_only,
    secure: cookie_config.secure,
    sameSite: cookie_config.same_site
  });
}

function inject_query_params(req, params) {
  const merged = { ...req.query };
  for (const key in params) {
    if (merged[key] === undefined) {
      merged[key] = params[key];
    }
  }
  Object.defineProperty(req, 'query', {
    value: merged,
    writable: true,
    enumerable: true,
    configurable: true
  });
  return req;
}

function request_to_user_id(req) {
  return req.sessionData.user.id;
}

function request_to_header(req, name) {
  const values = req.headersDistinct[name.toLowerCase()];
  if (values?.length !== 1) return null;
  return values[0];
}
