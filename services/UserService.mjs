'use strict';
export { UserService };
import { logger } from '../lib/logger.mjs';
import { UserPreference } from '../models/UserPreference.mjs';
import { UserSavedData, UserQueryData, SAVE_TYPE } from '../models/UserSavedData.mjs';
import {
  ApiKey,
  ApiKeyLimitError,
  API_KEYS_MAX_ACTIVE_PER_USER,
  api_key_expiry, 
  generate_api_key
} from '../models/ApiKey.mjs';
import {
  UserCanvas,
  CanvasGraph,
  CanvasShare,
  make_user_canvas_from_req,
  make_canvas_update_from_req,
  make_canvas_copy_from_req,
  make_canvas_element_update_from_req,
  make_graph_merge_from_req,
  make_graph_selection_from_req,
  make_graph_geometry_from_req,
  make_annotation_from_req,
  make_annotation_content_update_from_req,
  Graph
} from "#model/Canvas.mjs";
import {
  UserNode,
  UserEdge,
  make_user_node_from_req,
  make_user_edge_from_req,
  make_user_node_update_from_req,
  make_user_edge_update_from_req
} from "#model/UserEntity.mjs";
import {
  FilterState,
  make_filter_state_from_req,
  make_filter_state_update_from_req,
  make_filter_state_ref_from_req
} from "#model/FilterState.mjs";
import { WorkingViewRequestError } from "#model/WorkingView.mjs";

class UserService {
  constructor(
      userStore,
      userPreferenceStore,
      userSavedDataStore,
      canvasStore,
      apiKeyStore,
      userEntityStore,
      filterStateStore,
      queryViewStore,
      entitySigningSecret = null,
      translatorService = null) {
    this.userStore = userStore;
    this.preferenceStore = userPreferenceStore;
    this.savedDataStore = userSavedDataStore;
    this.canvasStore = canvasStore;
    this.entitySigningSecret = entitySigningSecret;
    this.apiKeyStore = apiKeyStore;
    this.userEntityStore = userEntityStore;
    this.filterStateStore = filterStateStore;
    this.queryViewStore = queryViewStore;
    this.translatorService = translatorService;
  }

  async getUserById(uid) {
    return this.userStore.retrieveUserById(uid);
  }

  // API keys
  async getUserApiKeys(uid, includeRevoked=false, includeExpired=false) {
    return this.apiKeyStore.retrieve_api_keys_by_user_id(uid, includeRevoked, includeExpired);
  }

  /* We store the raw key's hash and hand the plaintext back to the caller.
   * It cannot be recovered afterwards.
   */
  async createUserApiKey(uid, name, timeExpires = api_key_expiry()) {
    const rawKey = generate_api_key();
    const apiKey = await this.apiKeyStore.create_api_key(
      ApiKey.from_raw_key(uid, name, rawKey, timeExpires), API_KEYS_MAX_ACTIVE_PER_USER);
    if (apiKey === null) {
      throw new ApiKeyLimitError(
        `Active API key limit of ${API_KEYS_MAX_ACTIVE_PER_USER} reached. Revoke a key to create another.`);
    }
    return { apiKey: apiKey, key: rawKey };
  }

  async revokeUserApiKey(uid, keyId) {
    return this.apiKeyStore.revoke_api_key_by_id(keyId, uid);
  }

  // Preferences
  async getUserPreferences(uid) {
    let res = await this.preferenceStore.retrieveUserPreferencesById(uid);
    if (!res) {
      return null;
    } else {
      return this.preferenceArrayToObject(res);
    }
  }

  async updateUserPreferences(uid, userPreferences) {
    let prefArray = this.preferenceObjectToArray(userPreferences).map((e) => new UserPreference(e));
    return this.preferenceStore.updateUserPreferences(uid, prefArray);
  }

  // Queries
  async create_user_query(uid, query) {
    const userSavedData = new UserSavedData({
      user_id: uid,
      save_type: SAVE_TYPE.QUERY,
      ars_pkey: query.pk,
      data: new UserQueryData(query.metadata.query)
    });
    return this.savedDataStore.create_user_query(userSavedData, query.id);
  }

  async get_user_queries_map(uid, include_deleted, use_status) {
    return this.savedDataStore.retrieve_queries_map(uid, include_deleted, use_status);
  }

  // Saves
  async getUserSavesByUid(uid, includeDeleted=false, saveType=null) {
    return this.savedDataStore.retrieveUserSavedDataByUserId(uid, includeDeleted, saveType);
  }

  async saveUserData(userSavedData) {
    return this.savedDataStore.createUserSavedData(userSavedData);
  }

  async getUserSavesBy(uid, fields, includeDeleted=false) {
    return this.savedDataStore.retrieveUserSavedDataBy(uid, fields, includeDeleted);
  }

  async updateUserSave(saveData, includeDeleted=false) {
    return this.savedDataStore.updateUserSavedDataPartial(saveData, includeDeleted);
  }

  async updateUserSaveBatch(saveData) {
    return this.savedDataStore.updateUserSavedDataBatch(saveData);
  }

  async deleteUserSave(save_id) {
    return this.savedDataStore.deleteUserSavedDataById(save_id);
  }

  async deleteUserSaveBatch(uid, sids) {
    return this.savedDataStore.deleteUserSavedDataBatch(uid, sids);
  }

  async restoreUserSaveBatch(uid, sids) {
    return this.savedDataStore.restoreUserSavedDataBatch(uid, sids);
  }

  async get_user_canvases(user_id, include_deleted=false) {
    const rows = await this.canvasStore.get_canvases_by_user(user_id, include_deleted);
    const canvases = rows.map(row => new UserCanvas(row));
    return canvases;
  }

  async get_canvas_graph(user_id, canvas_id, include_deleted=false) {
    const graph = await this.canvasStore.get_canvas_graph_by_user(user_id, canvas_id, include_deleted);
    if (graph === null) return null;
    return new CanvasGraph(graph);
  }

  async merge_canvas_graph(user_id, canvas_id, graph_req) {
    const { graph, tag_descriptions } = make_graph_merge_from_req(graph_req, this.entitySigningSecret);
    const merged = await this.canvasStore.merge_canvas_graph(user_id, canvas_id, graph, tag_descriptions);
    if (merged === null) return null;
    await this._retain_graph_queries(graph);
    return new CanvasGraph(merged);
  }

  async update_canvas_node(user_id, canvas_id, id, node_req) {
    const fields = make_canvas_element_update_from_req(node_req);
    return this.canvasStore.update_canvas_node_by_user(user_id, canvas_id, id, fields);
  }

  async update_canvas_edge(user_id, canvas_id, id, edge_req) {
    const fields = make_canvas_element_update_from_req(edge_req);
    return this.canvasStore.update_canvas_edge_by_user(user_id, canvas_id, id, fields);
  }

  async set_canvas_graph_geometry(user_id, canvas_id, geometry_req) {
    const { node_moves, annotation_geometries } = make_graph_geometry_from_req(geometry_req);
    return this.canvasStore.set_canvas_graph_geometry_by_user(user_id, canvas_id, node_moves, annotation_geometries);
  }

  async trash_canvas_graph(user_id, canvas_id, graph_req) {
    const { node_ids, edge_ids, annotation_ids } = make_graph_selection_from_req(graph_req);
    const graph = await this.canvasStore.trash_canvas_graph_by_user(
      user_id, canvas_id, node_ids, edge_ids, annotation_ids);
    if (graph === null) return null;
    return new CanvasGraph(graph);
  }

  async restore_canvas_graph(user_id, canvas_id, graph_req) {
    const { node_ids, edge_ids, annotation_ids } = make_graph_selection_from_req(graph_req);
    const graph = await this.canvasStore.restore_canvas_graph_by_user(
      user_id, canvas_id, node_ids, edge_ids, annotation_ids);
    if (graph === null) return null;
    return new CanvasGraph(graph);
  }

  async create_canvas_annotation(user_id, canvas_id, annotation_req) {
    const annotation = make_annotation_from_req(canvas_id, annotation_req);
    return this.canvasStore.create_canvas_annotation(user_id, canvas_id, annotation);
  }

  async update_canvas_annotation_content(user_id, canvas_id, annotation_id, annotation_req) {
    const { content } = make_annotation_content_update_from_req(annotation_req);
    return this.canvasStore.update_canvas_annotation_content_by_user(user_id, canvas_id, annotation_id, content);
  }

  async get_canvas_shares(user_id, canvas_id) {
    const rows = await this.canvasStore.get_canvas_shares_by_user(user_id, canvas_id);
    if (rows === null) return null;
    return rows.map((row) => new CanvasShare(row));
  }

  async create_canvas_shares(user_id, canvas_ids) {
    const shares = canvas_ids.map((canvas_id) => new CanvasShare({ canvas_id: canvas_id, user_id: user_id }));
    const rows = await this.canvasStore.create_canvas_shares(shares);
    return rows.map((row) => new CanvasShare(row));
  }

  async delete_canvas_shares(user_id, canvas_id, share_ids) {
    return this.canvasStore.delete_canvas_shares_by_user(user_id, canvas_id, share_ids);
  }

  async get_shared_canvas_graph(share_id) {
    return this._read_shared_canvas(share_id,
      (user_id, canvas_id) => this.get_canvas_graph(user_id, canvas_id));
  }

  async get_shared_node_data(share_id, id) {
    return this._read_shared_canvas(share_id,
      (user_id, canvas_id) => this.canvasStore.get_node_data(user_id, canvas_id, id));
  }

  async get_shared_edge_data(share_id, id) {
    return this._read_shared_canvas(share_id,
      (user_id, canvas_id) => this.canvasStore.get_edge_data(user_id, canvas_id, id));
  }

  async get_user_nodes(user_id, include_deleted=false, ids=null) {
    const rows = await this.userEntityStore.get_user_nodes(user_id, include_deleted, ids);
    return rows.map((row) => new UserNode(row));
  }

  async get_user_edges(user_id, include_deleted=false, ids=null) {
    const rows = await this.userEntityStore.get_user_edges(user_id, include_deleted, ids);
    return rows.map((row) => new UserEdge(row));
  }

  async create_user_nodes(user_id, node_reqs) {
    const user_nodes = node_reqs.map((node_req) => make_user_node_from_req(user_id, node_req));
    const rows = await this.userEntityStore.create_user_nodes(user_nodes);
    return rows.map((row) => new UserNode(row));
  }

  async create_user_edges(user_id, edge_reqs) {
    const user_edges = edge_reqs.map((edge_req) => make_user_edge_from_req(user_id, edge_req));
    const rows = await this.userEntityStore.create_user_edges(user_edges);
    return rows.map((row) => new UserEdge(row));
  }

  async update_user_nodes(user_id, update_reqs) {
    const updates = update_reqs.map(({ id, update_req }) =>
      ({ id: id, fields: make_user_node_update_from_req(update_req) }));
    const rows = await this.userEntityStore.update_user_nodes(user_id, updates);
    return rows.map((row) => new UserNode(row));
  }

  async update_user_edges(user_id, update_reqs) {
    const updates = update_reqs.map(({ id, update_req }) =>
      ({ id: id, fields: make_user_edge_update_from_req(update_req) }));
    const rows = await this.userEntityStore.update_user_edges(user_id, updates);
    return rows.map((row) => new UserEdge(row));
  }

  async trash_user_nodes(user_id, ids) {
    return this.userEntityStore.trash_user_nodes(user_id, ids);
  }

  async trash_user_edges(user_id, ids) {
    return this.userEntityStore.trash_user_edges(user_id, ids);
  }

  async restore_user_nodes(user_id, ids) {
    return this.userEntityStore.restore_user_nodes(user_id, ids);
  }

  async restore_user_edges(user_id, ids) {
    return this.userEntityStore.restore_user_edges(user_id, ids);
  }

  async get_filter_states(user_id, include_deleted=false, include_hidden=false, ids=null) {
    const rows = await this.filterStateStore.get_filter_states(user_id, include_deleted, include_hidden, ids);
    return rows.map((row) => new FilterState(row));
  }

  async create_filter_states(user_id, filter_state_reqs) {
    const filter_states = filter_state_reqs.map((filter_state_req) =>
      make_filter_state_from_req(user_id, filter_state_req));
    const rows = await this.filterStateStore.create_filter_states(filter_states);
    return rows.map((row) => new FilterState(row));
  }

  async update_filter_states(user_id, update_reqs) {
    const updates = update_reqs.map(({ id, update_req }) =>
      ({ id: id, fields: make_filter_state_update_from_req(update_req) }));
    const rows = await this.filterStateStore.update_filter_states(user_id, updates);
    return rows.map((row) => new FilterState(row));
  }

  async trash_filter_states(user_id, ids) {
    return this.filterStateStore.trash_filter_states(user_id, ids);
  }

  async restore_filter_states(user_id, ids) {
    return this.filterStateStore.restore_filter_states(user_id, ids);
  }

  async get_query_views(user_id, query_pk, include_deleted=false, ids=null) {
    return this.queryViewStore.get_query_views(user_id, query_pk, include_deleted, ids);
  }

  async get_query_view(query_pk, id) {
    return this.queryViewStore.get_query_view(query_pk, id);
  }

  async create_query_view(user_id, query_pk, query_view_req) {
    const filter_state_ref = make_filter_state_ref_from_req(user_id, query_view_req);
    const filter_state_id = await this._resolve_filter_state_id(filter_state_ref);
    return this.queryViewStore.create_query_view(user_id, query_pk, filter_state_id);
  }

  async trash_query_views(user_id, query_pk, ids) {
    return this.queryViewStore.trash_query_views(user_id, query_pk, ids);
  }

  async restore_query_views(user_id, query_pk, ids) {
    return this.queryViewStore.restore_query_views(user_id, query_pk, ids);
  }

  async get_working_view(user_id, query_pk) {
    return this.queryViewStore.get_working_view(user_id, query_pk);
  }

  async set_working_view(user_id, query_pk, working_view_req) {
    let { filter_state_id, filter_state } = make_filter_state_ref_from_req(user_id, working_view_req);
    if (filter_state_id !== null) {
      [filter_state] = await this.filterStateStore.get_filter_states(user_id, true, true, [filter_state_id]);
      if (filter_state === undefined) {
        throw new WorkingViewRequestError(`Unknown filter state id: ${filter_state_id}`);
      }
    }
    return this.queryViewStore.set_working_view(user_id, query_pk, filter_state.version, filter_state.state);
  }

  async snapshot_working_view(user_id, query_pk) {
    const working_view = await this.queryViewStore.get_working_view(user_id, query_pk);
    if (working_view === null) return null;
    const filter_state = make_filter_state_from_req(user_id,
      { hidden: true, version: working_view.version, state: working_view.state });
    const filter_state_id = await this._resolve_filter_state_id({ filter_state_id: null, filter_state: filter_state });
    return this.queryViewStore.create_query_view(user_id, query_pk, filter_state_id);
  }

  async get_node_data(user_id, canvas_id, id) {
    return this.canvasStore.get_node_data(user_id, canvas_id, id);
  }

  async get_edge_data(user_id, canvas_id, id) {
    return this.canvasStore.get_edge_data(user_id, canvas_id, id);
  }

  async update_canvas(user_id, canvas_id, canvas_req) {
    const fields = make_canvas_update_from_req(canvas_req);
    const row = await this.canvasStore.update_canvas_by_user(user_id, canvas_id, fields);
    if (row === null) return null;
    const canvas = new UserCanvas({ user_id: user_id });
    canvas.populate_from_raw(row);
    return canvas;
  }

  async copy_canvas(user_id, canvas_id, copy_req) {
    return this._copy_canvas(user_id, canvas_id, user_id, copy_req);
  }

  async copy_shared_canvas(user_id, share_id, copy_req) {
    return this._read_shared_canvas(share_id,
      (owner_id, canvas_id) => this._copy_canvas(owner_id, canvas_id, user_id, copy_req));
  }

  async trash_canvases(user_id, canvas_ids) {
    return this.canvasStore.trash_canvases_by_user(user_id, canvas_ids);
  }

  async restore_canvases(user_id, canvas_ids) {
    return this.canvasStore.restore_canvases_by_user(user_id, canvas_ids);
  }

  async create_user_canvas(user_id, canvas_req) {
    const user_canvas = make_user_canvas_from_req(user_id, canvas_req);
    const graph = Graph.from_req(canvas_req, this.entitySigningSecret);
    const canvas = await this.canvasStore.create_user_canvas(user_canvas, graph);
    user_canvas.populate_from_raw(canvas);
    await this._retain_graph_queries(graph);
    return user_canvas;
  }

  // Utils
  preferenceArrayToObject(arr)  {
    var retval = {
      user_id: arr[0].user_id,
      preferences: {}
    };

    arr.forEach(function(pref) {
      retval.preferences[pref.pref_name] = {
        pref_value: pref.pref_value,
        pref_data_type: pref.pref_data_type,
        time_created: pref.time_created,
        time_updated: pref.time_updated
      };
    });
    return retval;
  }

  preferenceObjectToArray(obj) {
    var retval = [];

    for (var pref_name in obj.preferences) {
      retval.push({
        user_id: obj.user_id,
        pref_name: pref_name,
        pref_value: obj.preferences[pref_name].pref_value,
        pref_data_type: obj.preferences[pref_name].pref_data_type,
        time_created: obj.preferences[pref_name].time_created,
        time_updated: obj.preferences[pref_name].time_updated
      });
    }
    return retval;
  }

  async _resolve_filter_state_id(filter_state_ref) {
    if (filter_state_ref.filter_state_id !== null) return filter_state_ref.filter_state_id;
    const [filter_state] = await this.filterStateStore.create_filter_states([filter_state_ref.filter_state]);
    return filter_state.id;
  }

  async _copy_canvas(user_id, canvas_id, recipient_id, copy_req) {
    const { label, include_annotations } = make_canvas_copy_from_req(copy_req);
    const row = await this.canvasStore.copy_canvas_by_user(
      user_id, canvas_id, recipient_id, label, include_annotations);
    if (row === null) return null;
    const canvas = new UserCanvas({ user_id: recipient_id });
    canvas.populate_from_raw(row);
    return canvas;
  }

  async _read_shared_canvas(share_id, read) {
    const [share] = await this.canvasStore.get_canvas_shares([share_id]);
    if (share === undefined) return null;
    return read(share.user_id, share.canvas_id);
  }

  async _retain_graph_queries(graph) {
    if (this.translatorService === null) return;
    await Promise.all(graph.query_pks().map(async (pk) => {
      try {
        await this.translatorService.retainQuery(pk);
      } catch (err) {
        logger.warn(`Failed to retain query ${pk} for canvas: ${err.message}`);
      }
    }));
  }
}
