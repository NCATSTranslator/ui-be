export { ARSCallbackxQueryServiceAdapter };
import { logger } from '../lib/logger.mjs';
import * as cmn from '../lib/common.mjs';
import { merged_versions_to_aras } from '../lib/ARSClient.mjs';

class ARSCallbackxQueryServiceAdapter {
  processQueryUpdate(queryUpdate) {
    const eventType = cmn.json_get(queryUpdate, 'event_type');
    const update = {
      pk: cmn.json_get(queryUpdate, 'pk'),
      timestamp: cmn.json_get(queryUpdate, 'timestamp'),
      status: null,
      stats: null,
      aras: []
    };
    switch (eventType) {
      case _UPDATE_EVENT.MV_AVAILABLE:
      case _UPDATE_EVENT.ARS_COMPLETE: {
        update.aras = merged_versions_to_aras(cmn.json_get(queryUpdate, 'merged_versions_list'));
        const resultCount = cmn.json_get(queryUpdate, 'results_count', null);
        const auxGraphCount = cmn.json_get(queryUpdate, 'aux_graph_count', null);
        if (resultCount !== null || auxGraphCount !== null) {
          update.stats = {
            result_count: resultCount,
            aux_graph_count: auxGraphCount
          };
        }
        if (cmn.json_get(queryUpdate, 'complete')) {
          update.status = cmn.QUERY_STATUS.COMPLETE;
        } else {
          update.status = cmn.QUERY_STATUS.RUNNING;
        }
        break;
      }
      case _UPDATE_EVENT.MV_BEGUN:
      case _UPDATE_EVENT.ARA_COMPLETE:
        break; // We can ignore these events for now
      case _UPDATE_EVENT.ADMIN:
        update.status = cmn.QUERY_STATUS.COMPLETE;
        break;
      case _UPDATE_EVENT.ERROR:
        logger.error(`Received ARS callback error for query with PK ${update.pk}: ${queryUpdate.message}`);
        update.status = cmn.QUERY_STATUS.ERROR;
        break;
      default:
        throw new Error(`Unknown ARS callback event type: ${eventType}`);
    }
    return update;
  }
}

const _UPDATE_EVENT = Object.freeze({
  MV_AVAILABLE: 'merged_version_available',
  MV_BEGUN: 'merged_version_begun',
  ARA_COMPLETE: 'ara_response_complete',
  ARS_COMPLETE: 'last_merged_completed',
  ADMIN: 'admin',
  ERROR: 'ars_error'
});
