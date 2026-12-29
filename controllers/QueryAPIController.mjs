'use strict';
export { QueryAPIController };

import { validate as isUuid } from "uuid";
import { QUERY_SERVICE_MSG } from '../services/QueryService.mjs';
import * as cmn from '../lib/common.mjs';
import * as wutil from '../lib/webutils.mjs';
import * as trapi from '../lib/trapi/core.mjs';
import { set_route_detail, set_trace_attributes, with_span } from '../lib/otel-tracing.mjs';
import { logger } from "../lib/logger.mjs";

class QueryAPIController {
  constructor(config, translator_service, translator_service_fe_adapter,
      query_service, query_service_fe_adapter, user_service, filters, auth_service) {
    this.config = config;
    this.auth_service = auth_service;
    this.api_key = config.secrets.hmac.key;
    this.translator_service = translator_service;
    this.translator_service_fe_adapter = translator_service_fe_adapter;
    this.query_service = query_service;
    this.query_service_fe_adapter = query_service_fe_adapter;
    this.user_service = user_service;
    this.filters = filters;
    this.using_pubsub = this.config.ars_endpoint.use_pubsub;
    if (this.using_pubsub) {
      this.submit_query = this._submit_query_via_pubsub;
      this.get_query_status = this._get_query_status_via_pubsub;
      this.get_user_queries = this._get_user_queries_via_pubsub;
    } else {
      this.submit_query = this._submit_query_via_polling;
      this.get_query_status = this._get_query_status_via_polling;
      this.get_user_queries = this._get_user_queries_via_polling;
    }
    this.submit_query.bind(this);
    this.get_query_status.bind(this);
    this.get_user_queries.bind(this);
  }

  async get_query_result(req, res, _next) {
    if (!this._is_valid_query_result_request(req)) {
      return wutil.send_error(res, cmn.HTTP_CODE.BAD_REQUEST, 'Malformed Request');
    }
    try {
      const qid = req.params.qid;
      set_trace_attributes({ pk: qid });
      let results = await with_span('ars.get_results', {}, () =>
        this.translator_service.getResults(qid, this.filters));
      results = await with_span('ui.build_results', {}, () =>
        this.translator_service_fe_adapter.queryResultsToFE(
          results, this.config.max_hops, this.config.ara_to_infores_map));
      return res.status(cmn.HTTP_CODE.SUCCESS).json(results);
    } catch (err) {
      wutil.log_internal_server_error(req, err);
      return wutil.send_internal_server_error(res, err);
    }
  }

  async get_query_view(req, res, _next) {
    try {
      const query_view = await this.user_service.get_query_view(req.qid, req.view_id);
      if (query_view === null) {
        return wutil.send_error(res, cmn.HTTP_CODE.NOT_FOUND, `No query view found for id ${req.view_id}`);
      }
      return res.status(cmn.HTTP_CODE.SUCCESS).json(query_view);
    } catch (err) {
      wutil.log_internal_server_error(req, err);
      return wutil.send_internal_server_error(res, err);
    }
  }

  async update_query(req, res, _next) {
    const req_verification = this._is_valid_query_update_request(req);
    if (!req_verification.valid) {
      return wutil.send_error(res, req_verification.error_code, req_verification.error_msg);
    }
    try {
      const update = req.body;
      set_trace_attributes(_update_to_trace_attributes(update));
      set_route_detail(req, update.event_type);
      const query_service_msg = await this.query_service.processQueryUpdate(update);
      res.set(_CUSTOM_HEADERS.X_EVENT_SIG, cmn.generate_hmac_signature(JSON.stringify(res.body), this.api_key));
      return res.status(this._query_service_msg_to_http_code(query_service_msg)).send();
    } catch (err) {
      // TODO: Send errors at more granular level
      wutil.log_internal_server_error(req, err);
      return wutil.send_internal_server_error(res, err);
    }
  }

  async update_user_query(req, res, _next) {
    const user_query = req.body;
    if (!user_query) {
      return wutil.send_error(res, cmn.HTTP_CODE.BAD_REQUEST, `Expected body to contain user query. Got: ${JSON.stringify(user_query)}`);
    }
    const user_id = wutil.request_to_user_id(req);
    const sid = parseInt(user_query.sid, 10);
    const is_deleted = user_query.data.deleted;
    try {
      const user_saved_data = await this._update_user_query(user_id, sid, is_deleted, (store_user_query) => {
        store_user_query.data.bookmark_ids = user_query.data.bookmark_ids;
        store_user_query.data.title = user_query.data.title;
      });
      if (user_saved_data === null) {
        return wutil.send_error(res, cmn.HTTP_CODE.BAD_REQUEST, 'Failed to update user query. Does not exist');
      }
      user_query.data.time_updated = user_saved_data.time_updated;
      return res.status(cmn.HTTP_CODE.SUCCESS).json(user_query);
    }
    catch (err) {
      wutil.log_internal_server_error(req, err);
      return wutil.send_internal_server_error(res, `Database failed to update given user query: ${JSON.stringify(user_query)}`);
    }
  }

  async touch_user_query(req, res, _next) {
    const sid = parseInt(req.body?.sid, 10);
    const user_id = wutil.request_to_user_id(req);
    const is_deleted = false;
    try {
      const user_saved_data = await this._update_user_query(user_id, sid, is_deleted, (store_user_query) => {
        store_user_query.data.last_seen = new Date();
      });
      if (user_saved_data === null) throw Error(`Failed to update user query. User query with id ${sid} not exist`);
      const update = {
        sid: sid,
        data: { last_seen: user_saved_data.data.last_seen }
      };
      return res.status(cmn.HTTP_CODE.SUCCESS).json(update);
    } catch (err) {
      wutil.log_internal_server_error(req, err);
      return wutil.send_internal_server_error(res, `Database failed to update given sid: ${sid}`);
    }
  }

  async copy_user_query(req, res, _next) {
    // user_id is valid because of session authentication middleware
    const user_id = wutil.request_to_user_id(req);
    const pk = req.body?.pk;
    if (!isUuid(pk)) {
      return wutil.send_error(res, cmn.HTTP_CODE.BAD_REQUEST, `PK is not a UUID: ${pk}`);
    }
    try {
      const query = await this.query_service.getQueryByPk(pk);
      // TODO:[error] revisit what to do if a query is missing
      if (cmn.is_missing(query)) {
        return wutil.send_error(res, cmn.HTTP_CODE.BAD_REQUEST, `Unknown PK: ${pk}`);
      }
      const _user_query = await this.user_service.create_user_query(user_id, query);
      return res.status(cmn.HTTP_CODE.SUCCESS).send("OK");
    } catch (err) {
      wutil.log_internal_server_error(req, err);
      return wutil.send_internal_server_error(res, `Query creation failed for PK: ${pk}`);
    }
  }

  async delete_user_queries(req, res, _next) {
    const query_ids = await req.body;
    if (!cmn.is_array(query_ids)) {
      return wutil.send_error(res, cmn.HTTP_CODE.BAD_REQUEST, `Expected body to be JSON array. Got: ${JSON.stringify(query_ids)}`);
    }
    const user_id = wutil.request_to_user_id(req);
    try {
      const _ = await this.user_service.deleteUserSaveBatch(user_id, query_ids);
      return res.sendStatus(cmn.HTTP_CODE.SUCCESS);
    } catch (err) {
      wutil.log_internal_server_error(req, `Failed to update queries from the database. Got error: ${err}`);
      return wutil.send_internal_server_error(res, 'Failed to update queries from the database');
    }
  }

  async restore_user_queries(req, res, _next) {
    const query_ids = await req.body;
    if (!cmn.is_array(query_ids)) {
      return wutil.send_error(res, cmn.HTTP_CODE.BAD_REQUEST, `Expected body to be JSON array. Got: ${JSON.stringify(query_ids)}`);
    }
    const user_id = wutil.request_to_user_id(req);
    let queries = null;
    try {
      const _ = await this.user_service.restoreUserSaveBatch(user_id, query_ids);
      return res.sendStatus(cmn.HTTP_CODE.SUCCESS);
    } catch (err) {
      wutil.log_internal_server_error(req, `Failed to update queries from the database. Got error: ${err}`);
      return wutil.send_internal_server_error(res, 'Failed to update queries from the database');
    }
  }

  async _submit_query_via_pubsub(req, res, _next) {
    this._log_query_submission_request(req);
    if (!this._is_valid_query_submission_request(req)) {
      return wutil.send_error(res, cmn.HTTP_CODE.BAD_REQUEST, 'Malformed request');
    }
    const query_request = req.body;
    const pid = query_request.pid;
    const user_id = this._request_to_optional_user_id(req);
    if (pid && user_id === null) {
      return wutil.send_error(res, cmn.HTTP_CODE.UNAUTHORIZED, 'Log in to add a query to a project');
    }
    try {
      let project = null;
      if (pid) {
        const projects = await this.user_service.getUserSavesBy(user_id, {id: pid});
        if (!projects || cmn.is_array_empty(projects)) {
          throw new Error(`Submitted query includes unknown PID: ${pid}`);
        }
        project = projects[0];
        req.log.info({project: project});
      }
      const trapi_query = this.translator_service.inputToQuery(query_request);
      req.log.info({query: trapi_query});
      const submit_resp = await this.translator_service.submitQuery(trapi_query);
      req.log.info({arsqueryresp: submit_resp});
      const pk = trapi.get_pk(submit_resp);
      if (!pk) throw new Error(`ARS query submission response has no PK: ${submit_resp}`);
      set_trace_attributes({ pk });
      const query = await this.query_service.createQuery(pk, req.body);
      if (!query) throw new Error(`Failed to create query with PK: ${pk}`);
      //TODO: verify subscribe response
      const _subscribe_resp = await this.translator_service.subscribeQuery(pk);
      if (user_id !== null) {
        const user_query = await this.user_service.create_user_query(user_id, query);
        if (user_query === null) {
          throw new Error(`User service failed to create entry for query ${query.id} and user ${user_id}`);
        }
      }
      if (pid) {
        project.data.pks.push(pk);
        const updated_project = await this.user_service.updateUserSave(project);
        if (!updated_project) {
          throw new Error(`Error updating project: ${pid} with PK: ${pk}`);
        }
      }
      return res.status(200).json(this.query_service_fe_adapter.querySubmitToFE(query));
    } catch (err) {
      wutil.log_internal_server_error(req, err);
      return wutil.send_internal_server_error(res, err);
    }
  }

  async _get_query_status_via_pubsub(req, res, _next) {
    if (!this._is_valid_query_result_request(req)) {
      return wutil.send_error(res, cmn.HTTP_CODE.BAD_REQUEST, 'Malformed Request');
    }
    try {
      const qid = req.params.qid;
      const query_model = await this.query_service.getQueryByPk(qid);
      let status = null;
      if (query_model) {
        status = this.query_service_fe_adapter.queryStatusToFE(query_model);
      } else {
        const status_resp = await this.translator_service.getQueryStatus(qid, this.filters);
        status = this.translator_service_fe_adapter.queryStatusToFE(status_resp);
      }
      return res.status(cmn.HTTP_CODE.SUCCESS).json(status);
    } catch (err) {
      wutil.log_internal_server_error(req, err);
      return wutil.send_internal_server_error(res, err);
    }
  }

  async _get_user_queries_via_pubsub(req, res, _next) {
    const user_id = wutil.request_to_user_id(req);
    const include_deleted = req.query.include_deleted === 'true';
    try {
      const user_queries = await this.user_service.get_user_queries_map(user_id, include_deleted, this.using_pubsub);
      return res.status(cmn.HTTP_CODE.SUCCESS).json([...user_queries.values()]);
    } catch (err) {
      wutil.log_internal_server_error(req, err);
      wutil.log_internal_server_error(req, `Failed to get queries status for the current user: ${user_id}`);
      return wutil.send_internal_server_error(res, 'Failed to get queries status for the current user');
    }
  }

  async _submit_query_via_polling(req, res, _next) {
    this._log_query_submission_request(req);
    if (!this._is_valid_query_submission_request(req)) {
      return wutil.send_error(res, cmn.HTTP_CODE.BAD_REQUEST, 'Malformed request');
    }
    const query_request = req.body;
    const pid = parseInt(query_request.pid, 10);
    const user_id = this._request_to_optional_user_id(req);
    if (pid && user_id === null) {
      return wutil.send_error(res, cmn.HTTP_CODE.UNAUTHORIZED, 'Log in to add a query to a project');
    }
    try {
      let project = null;
      if (pid) {
        const projects = await this.user_service.getUserSavesBy(user_id, {id: pid});
        if (!projects) {
          throw new Error(`Submitted query includes unknown PID: ${pid}`);
        }
        req.log.info({projects: projects});
        project = projects[0];
      }
      const trapi_query = this.translator_service.inputToQuery(req.body);
      const submit_resp = await this.translator_service.submitQuery(trapi_query);
      req.log.info({ltype: 'query-submission', query_params: req.body, ars_response: submit_resp}, 'Query submission and response');
      const pk = trapi.get_pk(submit_resp);
      if (user_id !== null) {
        const query = await this.query_service.createQuery(pk, req.body);
        const user_query = await this.user_service.create_user_query(user_id, query);
        if (user_query === null) {
          throw new Error(`User service failed to create entry for query ${query.id} and user ${user_id}`);
        }
      }
      if (pid) {
        project.data.pks.push(pk);
        const updated_project = await this.user_service.updateUserSave(project);
        if (!updated_project) {
          throw new Error(`Error updating project: ${pid} with PK: ${pk}`);
        }
      }
      return res.status(200).json(this.translator_service_fe_adapter.querySubmitToFE(submit_resp));
    } catch (err) {
      wutil.log_internal_server_error(req, err);
      return wutil.send_internal_server_error(res, err);
    }
  }

  async _get_query_status_via_polling(req, res, _next) {
    if (!this._is_valid_query_result_request(req)) {
      return wutil.send_error(res, 400, 'Malformed Request');
    }
    try {
      const qid = req.params.qid;
      const status_resp = await this.translator_service.getQueryStatus(qid, this.filters);
      logger.debug({ltype: 'query-status from service', statusResp: status_resp});
      const retval = this.translator_service_fe_adapter.queryStatusToFE(status_resp);
      logger.debug({ltype: 'query-status after adapter', value: retval});
      return res.status(200).json(retval);
    } catch (err) {
      wutil.log_internal_server_error(req, err);
      return wutil.send_internal_server_error(res, err);
    }
  }

  async _get_user_queries_via_polling(req, res, _next) {
    const user_id = wutil.request_to_user_id(req);
    const include_deleted = req.query.include_deleted === 'true';
    try {
      const user_queries = await this.user_service.get_user_queries_map(user_id, include_deleted, this.using_pubsub);
      const pks = [...user_queries.keys()];
      const resps = await Promise.all(pks.map(pk => this.translator_service.getQueryStatus(pk, this.filters)));
      for (const resp of resps) {
        const status_model = this.translator_service_fe_adapter.queryStatusToFE(resp);
        const user_query = user_queries.get(status_model.data.qid);
        user_query.status = status_model.status;
        user_query.data.aras = status_model.data.aras;
      }
      return res.status(cmn.HTTP_CODE.SUCCESS).json([...user_queries.values()]);
    } catch (err) {
      wutil.log_internal_server_error(req, err);
      wutil.log_internal_server_error(req, `Failed to get queries status for the current user: ${user_id}`);
      return wutil.send_internal_server_error(res, 'Failed to get queries status for the current user');
    }
  }

  _is_valid_query_submission_request(req) {
    return cmn.is_object(req.body);
  }

  _request_to_optional_user_id(req) {
    if (!this.auth_service.isSessionStatusValid(req.sessionData.status)) return null;
    return wutil.request_to_user_id(req);
  }

  _is_valid_query_result_request(req) {
    return Object.hasOwn(req.params, 'qid') && req.params.qid;
  }

  _is_valid_query_update_request(req) {
    const req_verification = {
      valid: true,
      error_code: null,
      error_msg: ''
    };
    const signature = req.headers[_CUSTOM_HEADERS.X_EVENT_SIG];
    if (!signature) {
      req_verification.valid = false;
      req_verification.error_code = cmn.HTTP_CODE.BAD_REQUEST;
      req_verification.error_msg = 'Signature not provided';
    } else if (!cmn.verify_hmac_signature(signature, req.rawBody, this.api_key)) {
      req_verification.valid = false;
      req_verification.error_code = cmn.HTTP_CODE.UNAUTHORIZED;
      req_verification.error_msg = 'Invalid signature provided';
    }
    return req_verification;
  }

  async _update_user_query(user_id, sid, is_deleted, update) {
    let user_saved_data = await this.user_service.getUserSavesBy(user_id, {id: sid}, is_deleted);
    if (!user_saved_data) return null;
    user_saved_data = user_saved_data[0];
    update(user_saved_data);
    user_saved_data = await this.user_service.updateUserSave(user_saved_data, is_deleted);
    if (!user_saved_data) throw Error('PANIC: Database failed to update user query but did not throw');
    return user_saved_data;
  }

  _log_query_submission_request(req) {
    req.log.info({reqBody: req.body});
  }

  _query_service_msg_to_http_code(msg) {
    switch (msg) {
      case QUERY_SERVICE_MSG.UPDATE_IGNORED:
      case QUERY_SERVICE_MSG.UPDATE_SUCCESS:  return cmn.HTTP_CODE.SUCCESS;
      case QUERY_SERVICE_MSG.QUERY_NOT_FOUND: return cmn.HTTP_CODE.BAD_REQUEST;
      case QUERY_SERVICE_MSG.QUERY_COMPLETE:  return cmn.HTTP_CODE.GONE;
      default: throw new Error(`Unknown query service message: ${msg}`);
    }
  }
}

const _CUSTOM_HEADERS = Object.freeze({
  X_EVENT_SIG: 'x-event-signature'
});

/* Pick the parts of an ARS callback to record on its span. Tolerates missing or malformed fields. */
function _update_to_trace_attributes(update) {
  const attributes = { pk: update.pk, event_type: update.event_type };
  // Pairs of [message pk, agent], oldest first
  const versions = cmn.is_array(update.merged_versions_list) ? update.merged_versions_list : [];
  switch (update.event_type) {
    case 'ara_response_complete':
      return { ...attributes, agent: update.ara_name, message_pk: update.child_uuid,
        ara_response_status: update.ara_response_status, ara_n_results: update.ara_n_results };
    case 'merged_version_begun': {
      const newest = versions.at(-1);
      return { ...attributes, 'merge.agent': newest?.[1], message_pk: newest?.[0] };
    }
    case 'merged_version_available': {
      const version = versions.find((v) => v?.[0] === update.merged_version);
      return { ...attributes, 'merge.agent': version?.[1], message_pk: update.merged_version };
    }
    case 'merged_version_failed':
      return { ...attributes, 'merge.agent': update.agent_name, reason: update.reason };
    case 'last_merged_completed':
      return { ...attributes, results_count: update.results_count, aux_graph_count: update.aux_graph_count };
    case 'ars_error':
      return { ...attributes, message: update.message };
    default:
      return attributes;
  }
}
