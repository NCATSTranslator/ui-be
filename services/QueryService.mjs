export { QueryService, QUERY_SERVICE_MSG };
import { Query, QueryMetadata } from '../models/Query.mjs';
import * as cmn from '../lib/common.mjs';

const QUERY_SERVICE_MSG = Object.freeze({
  UPDATE_SUCCESS:  0,
  QUERY_NOT_FOUND: 1,
  QUERY_COMPLETE:  2,
  UPDATE_IGNORED:  3
});

class QueryService {
  constructor(queryStore, clientAdapter) {
    this._queryStore = queryStore;
    this._clientAdapter = clientAdapter;
  }

  async stop() {
    await this._queryStore.pool.end();
  }

  async getQueryById(qid) {
    return this._queryStore.retrieveQueryById(qid);
  }

  async getQueryByPk(pk) {
    return this._queryStore.retrieveQueryByPk(pk);
  }

  async processQueryUpdate(update) {
    update = this._clientAdapter.processQueryUpdate(update);
    switch(update.status) {
      case cmn.QUERY_STATUS.RUNNING:
      case cmn.QUERY_STATUS.COMPLETE: return this._handleUpdate(update);
      case cmn.QUERY_STATUS.ERROR:    return this._handleUpdateError(update);
      default: return QUERY_SERVICE_MSG.UPDATE_IGNORED
    }
  }

  async createQuery(pk, queryReq, status = cmn.QUERY_STATUS.RUNNING) {
    const query = new Query({pk: pk, status: status, metadata: new QueryMetadata(queryReq)});
    const storeQueryModel = await this._queryStore.createQuery(query);
    if (storeQueryModel === null) throw new Error(`Query store failed to create new query with PK: ${pk}`);
    return storeQueryModel;
  }

  async get_stale_queries() {
    return this._queryStore.get_stale_queries();
  }

  async delete_unowned_queries() {
    return this._queryStore.delete_unowned_queries();
  }

  async time_out_queries() {
    return this._queryStore.time_out_queries();
  }

  async get_query_ids_by_status(status, after_id, limit) {
    return this._queryStore.get_query_ids_by_status(status, after_id, limit);
  }

  async set_query_status(pks, from_status, to_status) {
    return this._queryStore.set_query_status(pks, from_status, to_status);
  }

  // Query writes should normally occur due to the ARS publishing an update. Only use this function
  // in very special cases.
  async UNSAFE_update_stale_queries(queries) {
    return this._queryStore.UNSAFE_update_stale_queries(queries);
  }

  async _handleUpdate(update) {
    const pk = update.pk;
    let storeQueryModel = await this.getQueryByPk(pk);
    if (storeQueryModel === null) return QUERY_SERVICE_MSG.QUERY_NOT_FOUND;
    if (storeQueryModel.status !== cmn.QUERY_STATUS.RUNNING) return QUERY_SERVICE_MSG.QUERY_COMPLETE
    // TODO: Report a merged list that shrank or changed order, which the ARS should never send.
    // Not implemented because updates can arrive out of order, so a shorter list here is usually just a late update.
    if (update.status === cmn.QUERY_STATUS.COMPLETE ||
        update.aras.length > storeQueryModel.metadata.aras.length) {
      // TODO: Optimize to only update the metadata if needed
      if (!cmn.is_array_empty(update.aras)) {
        storeQueryModel.setAras(update.aras);
      }
      storeQueryModel.setStatus(update.status);
      if (update.stats !== null) {
        storeQueryModel.setStatistics(update.stats);
      }
      storeQueryModel = await this._queryStore.updateQuery(storeQueryModel);
      if (storeQueryModel === null) throw new Error(`Failed to update database for PK: ${pk}`);
    }

    return QUERY_SERVICE_MSG.UPDATE_SUCCESS;
  }

  async _handleUpdateError(update) {
    const pk = update.pk
    let storeQueryModel = await this.getQueryByPk(pk);
    if (storeQueryModel === null) return QUERY_SERVICE_MSG.QUERY_NOT_FOUND;
    storeQueryModel.setStatus(cmn.QUERY_STATUS.ERROR);
    storeQueryModel = await this._queryStore.updateQuery(storeQueryModel);
    if (storeQueryModel === null) throw new Error(`Failed to update database for PK: ${pk}`);
    return QUERY_SERVICE_MSG.UPDATE_SUCCESS;
  }
}

