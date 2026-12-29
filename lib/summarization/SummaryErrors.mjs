export {
  SummaryErrors,
  DROPPED,
  REASON
}

const DROPPED = Object.freeze({
  RESULT: 'result',
  ANALYSIS: 'analysis',
  EDGE: 'edge',
  PROPERTY: 'property'
});

const REASON = Object.freeze({
  NODE_BINDING_MISSING: 'node_binding_missing',
  BOUND_NODE_NOT_IN_KNOWLEDGE_GRAPH: 'bound_node_not_in_knowledge_graph',
  RESULT_HAS_NO_PATHS: 'result_has_no_paths',
  RESULT_HAS_NO_ROOT_PATHS: 'result_has_no_root_paths',
  ANALYSIS_HAS_NO_RESOURCE_ID: 'analysis_has_no_resource_id',
  ANALYSIS_HAS_UNKNOWN_RESOURCE_ID: 'analysis_has_unknown_resource_id',
  ANALYSIS_CONSTRUCTION_FAILED: 'analysis_construction_failed',
  ANALYSIS_PRODUCED_NO_PATHS: 'analysis_produced_no_paths',
  EDGE_NOT_IN_KNOWLEDGE_GRAPH: 'edge_not_in_knowledge_graph',
  AUX_GRAPH_NOT_IN_MESSAGE: 'aux_graph_not_in_message',
  SUPPORT_GRAPH_PRODUCED_NO_PATHS: 'support_graph_produced_no_paths',
  EDGE_SOURCE_HAS_UNKNOWN_INFORES: 'edge_source_has_unknown_infores',
  EDGE_HAS_NO_PRIMARY_SOURCE: 'edge_has_no_primary_source',
  EDGE_IS_MISSING_PROPERTIES: 'edge_is_missing_properties',
  EDGE_HAS_NON_BIOLINK_PREDICATE: 'edge_has_non_biolink_predicate',
  PROPERTY_RULE_FAILED: 'property_rule_failed',
  UNEXPECTED_EXCEPTION: 'unexpected_exception'
});

class SummaryErrors {
  constructor(keep_items = false) {
    if (typeof keep_items !== 'boolean') {
      throw new TypeError(`Expected argument keep_items to be of type boolean, got: ${keep_items}`);
    }

    this.keep_items = keep_items;
    this.groups = new Map();
  }

  record(dropped, reason, agent, item) {
    const group_key = JSON.stringify([dropped, reason, agent]);
    let group = this.groups.get(group_key);
    if (group === undefined) {
      group = { dropped: dropped, reason: reason, agent: agent, count: 0, items: new Map() };
      this.groups.set(group_key, group);
    }
    if (dropped === DROPPED.PROPERTY) {
      const item_key = JSON.stringify(item);
      if (!group.items.has(item_key)) {
        group.items.set(item_key, item);
        group.count += 1;
      }
      return;
    }
    if (dropped !== DROPPED.EDGE || item.analysis_index === undefined) {
      group.count += 1;
      if (this.keep_items) {
        group.items.set(JSON.stringify(item), item);
      }
      return;
    }

    const { result_index, analysis_index, ...edge } = item;
    const edge_key = JSON.stringify(edge);
    let folded = group.items.get(edge_key);
    if (folded === undefined) {
      folded = { ...edge, analyses: [] };
      group.items.set(edge_key, folded);
      group.count += 1;
    }
    if (this.keep_items) {
      folded.analyses.push({ result_index: result_index, analysis_index: analysis_index });
    }
  }

  counts() {
    return [...this.groups.values()].map((group) => {
      return { dropped: group.dropped, reason: group.reason, agent: group.agent, count: group.count };
    });
  }

  to_obj() {
    if (!this.keep_items) return [];
    return [...this.groups.values()].map((group) => {
      return {
        dropped: group.dropped,
        reason: group.reason,
        agent: group.agent,
        count: group.count,
        items: [...group.items.values()]
      };
    });
  }
}
