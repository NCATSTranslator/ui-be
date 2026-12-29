'use strict';
export {
  answers_to_summary_fragments,
  answer_to_fragments,
  result_to_fragment,
  analysis_to_fragment,
  gen_knode_transforms,
  gen_kedge_transforms,
  make_error_fragment,
  SummaryFragment,
  SummaryFragmentEdges,
  MissingInforesError,
  InvalidEdgeSourcesError,
  NodeBindingNotFoundError,
  _make_fragment_config,
  _get_result_endpoints,
  _flatten_binding,
  _get_result_scoring_components,
  _make_knode_transform,
  _make_kedge_transform,
  _get_knowledge_level
}

import * as cmn from '../common.mjs';
import * as bl from '../biolink-model.mjs';
import * as trapi from '../trapi/core.mjs';
import * as sa from './summary-analysis.mjs';
import * as id from './identifiers.mjs';
import { SummaryEdge } from './SummaryEdge.mjs';
import { DROPPED, REASON } from './SummaryErrors.mjs';

function answers_to_summary_fragments(answers, knode_rules, kedge_rules, feature_config) {
  const config = _make_fragment_config(knode_rules, kedge_rules, feature_config);
  const errors = {};
  const fragments = answers.flatMap(answer => answer_to_fragments(answer, config, errors));
  return [fragments, errors];
}

function answer_to_fragments(answer, config, errors) {
  const results = trapi.get_results(answer);
  if (!results) return [];

  const kgraph = trapi.get_kgraph(answer);
  const aux_graphs = trapi.get_auxiliary_graphs(answer);
  const [start_key, end_key] = trapi.message_to_endpoints(answer);
  const eid_cache = new Map();
  const fragments = [];
  for (const [result_index, result] of results.entries()) {
    const fragment = result_to_fragment(
      result, kgraph, aux_graphs, start_key, end_key, config, errors, eid_cache);
    for (const error of fragment.errors) {
      error.item = { result_index: result_index, ...error.item };
    }
    if (!fragment.is_empty() || !cmn.is_array_empty(fragment.errors)) {
      fragments.push(fragment);
    }
  }
  return fragments;
}

function result_to_fragment(result, kgraph, aux_graphs, start_key, end_key, config, errors, eid_cache) {
  try {
    const [start, ends] = _get_result_endpoints(result, start_key, end_key, kgraph);
    const analyses = trapi.get_analyses(result);
    const fragment = analyses.reduce(
      (merged, analysis, analysis_index) => {
        const analysis_fragment = analysis_to_fragment(
          analysis, kgraph, aux_graphs, start, ends, config, errors, eid_cache);
        for (const error of analysis_fragment.errors) {
          error.item = { analysis_index: analysis_index, ...error.item };
        }
        return merged.merge(analysis_fragment);
      },
      new SummaryFragment());

    if (cmn.is_array_empty(fragment.paths)) {
      fragment.push_error(DROPPED.RESULT, REASON.RESULT_HAS_NO_PATHS, 'unknown', { result_node: start });
    }
    if (!fragment.is_empty()) {
      const rid = id.gen_nid(start, kgraph);
      fragment.push_score(rid, _get_result_scoring_components(result));
    }

    return fragment;
  } catch (err) {
    if (err instanceof NodeBindingNotFoundError) {
      if (err.node === null) {
        return make_error_fragment(DROPPED.RESULT, REASON.NODE_BINDING_MISSING, 'unknown',
          { query_node: err.query_node });
      }
      return make_error_fragment(DROPPED.RESULT, REASON.BOUND_NODE_NOT_IN_KNOWLEDGE_GRAPH, 'unknown',
        { query_node: err.query_node, node: err.node });
    }

    return make_error_fragment(DROPPED.RESULT, REASON.UNEXPECTED_EXCEPTION, 'unknown',
      { exception: err.stack });
  }
}

function analysis_to_fragment(analysis, kgraph, aux_graphs, start, ends, config, errors, eid_cache) {
  const agent = trapi.get_resource_id(analysis);
  if (!agent) {
    const no_agent_fragment = new SummaryFragment();
    no_agent_fragment.push_error(DROPPED.ANALYSIS, REASON.ANALYSIS_HAS_NO_RESOURCE_ID, 'unknown',
      { result_node: start });
    return no_agent_fragment;
  }
  if (!bl.is_valid_infores(agent)) {
    const unknown_agent_fragment = new SummaryFragment();
    unknown_agent_fragment.push_error(DROPPED.ANALYSIS, REASON.ANALYSIS_HAS_UNKNOWN_RESOURCE_ID, agent,
      { result_node: start });
    return unknown_agent_fragment;
  }

  let fragment;
  let removed_edge_ids = [];
  try {
    const summary_analysis = sa.analysis_to_summary_analysis(analysis, kgraph, aux_graphs);
    if (!summary_analysis) {
      return make_error_fragment(DROPPED.ANALYSIS, REASON.ANALYSIS_CONSTRUCTION_FAILED, agent,
        { result_node: start });
    }
    removed_edge_ids = summary_analysis.removed_edge_ids;
    const analysis_paths = sa.gen_analysis_paths(summary_analysis, kgraph, start, ends, config.max_path_len);
    const [summary_paths, summary_edges] = sa.summary_analysis_to_summary_paths_and_edges(
      summary_analysis, analysis_paths, kgraph, config.replace_indirect_edges, eid_cache);
    const analysis_context = {
      agent: agent,
      errors: errors
    };
    const knode_transforms = gen_knode_transforms(
      summary_analysis.node_ids, kgraph, config.knode_rules, analysis_context);
    const kedge_transforms = gen_kedge_transforms(
      summary_edges, kgraph, config.kedge_rules, analysis_context);
    fragment = new SummaryFragment(
      [agent],
      summary_paths,
      knode_transforms,
      new SummaryFragmentEdges(summary_edges, kedge_transforms)
    );
    if (cmn.is_array_empty(summary_paths)) {
      fragment.push_error(DROPPED.ANALYSIS, REASON.ANALYSIS_PRODUCED_NO_PATHS, agent, { result_node: start });
    }
  } catch (err) {
    if (err instanceof sa.EmptyRootGraphError) {
      removed_edge_ids = err.removed_edge_ids;
      fragment = make_error_fragment(DROPPED.ANALYSIS, REASON.ANALYSIS_CONSTRUCTION_FAILED, agent,
        { result_node: start });
    } else if (err instanceof trapi.EdgeBindingNotFoundError) {
      fragment = make_error_fragment(DROPPED.ANALYSIS, REASON.EDGE_NOT_IN_KNOWLEDGE_GRAPH, agent,
        { result_node: start, edge: err.edge_binding });
    } else if (err instanceof trapi.AuxGraphNotFoundError) {
      fragment = make_error_fragment(DROPPED.ANALYSIS, REASON.AUX_GRAPH_NOT_IN_MESSAGE, agent,
        { result_node: start, aux_graph: err.aux_graph_binding });
    } else if (err instanceof sa.IncompleteEdgesError) {
      fragment = make_error_fragment(DROPPED.ANALYSIS, REASON.EDGE_IS_MISSING_PROPERTIES, agent,
        { result_node: start, edges: err.edges });
    } else if (err instanceof sa.MissingSupportPathsError) {
      fragment = make_error_fragment(DROPPED.ANALYSIS, REASON.SUPPORT_GRAPH_PRODUCED_NO_PATHS, agent,
        { result_node: start, aux_graph: err.graph_id, supported_edge: err.edge_binding });
    } else if (err instanceof InvalidEdgeSourcesError) {
      fragment = new SummaryFragment([agent]);
      if (!cmn.is_array_empty(err.unknown_infores)) {
        fragment.push_error(DROPPED.ANALYSIS, REASON.EDGE_SOURCE_HAS_UNKNOWN_INFORES, agent,
          { result_node: start, edges: err.unknown_infores });
      }
      if (!cmn.is_array_empty(err.no_primary_source)) {
        fragment.push_error(DROPPED.ANALYSIS, REASON.EDGE_HAS_NO_PRIMARY_SOURCE, agent,
          { result_node: start, edges: err.no_primary_source });
      }
    } else {
      fragment = make_error_fragment(DROPPED.ANALYSIS, REASON.UNEXPECTED_EXCEPTION, agent,
        { result_node: start, exception: err.stack });
    }
  }

  for (const eid of removed_edge_ids) {
    fragment.push_error(DROPPED.EDGE, REASON.EDGE_HAS_NON_BIOLINK_PREDICATE, agent,
      { edge: eid, predicate: trapi.get_predicate(trapi.get_kedge(eid, kgraph)) });
  }
  return fragment;
}

function gen_knode_transforms(node_ids, kgraph, knode_rules, context) {
  return node_ids.map(nid => {
    const knode = trapi.get_knode(nid, kgraph);
    return _make_knode_transform(nid, knode, knode_rules, context);
  });
}

function gen_kedge_transforms(summary_edges, kgraph, kedge_rules, context) {
  const kedge_transforms = [];
  const unknown_infores = new Map();
  const no_primary_source = new Set();
  for (const [eid, edge] of Object.entries(summary_edges)) {
    for (const eb of edge.metadata.edge_bindings) {
      const kedge = trapi.get_kedge(eb, kgraph);
      try {
        kedge_transforms.push(_make_kedge_transform(eid, kedge, kedge_rules, { ...context, source: { edge: eb } }));
      } catch (err) {
        if (err instanceof MissingInforesError) {
          unknown_infores.set(eb, err.infores);
        } else if (err instanceof trapi.MissingPrimarySourceError) {
          no_primary_source.add(eb);
        } else {
          throw err;
        }
      }
    }
  }
  if (unknown_infores.size > 0 || no_primary_source.size > 0) {
    throw new InvalidEdgeSourcesError(
      [...unknown_infores].map(([edge, infores]) => ({ edge: edge, infores: infores })),
      [...no_primary_source].map((edge) => ({ edge: edge })));
  }
  return kedge_transforms;
}

function make_error_fragment(dropped, reason, agent, item) {
  const fragment = new SummaryFragment();
  fragment.push_agent(agent);
  fragment.push_error(dropped, reason, agent, item);
  return fragment;
}

class SummaryFragment {
  constructor(agents, paths, nodes, edges, scores, errors) {
    this.agents = agents || [];
    this.paths = paths || [];
    this.nodes = nodes || [];
    this.edges = edges || new SummaryFragmentEdges();
    this.scores = scores || {};
    this.errors = errors || [];
  }

  is_empty() {
    return cmn.is_array_empty(this.paths)
      && cmn.is_array_empty(this.nodes)
      && this.edges.is_empty();
  }

  push_score(rid, scoring_components) {
    const result_scores = cmn.json_set_default_and_get(this.scores, rid, []);
    result_scores.push(scoring_components);
  }

  push_agent(agent) {
    this.agents.push(agent);
  }

  push_error(dropped, reason, agent, item) {
    this.errors.push({ dropped: dropped, reason: reason, agent: agent, item: item });
  }

  merge(fragment) {
    this.agents.push(...fragment.agents);
    this.paths.push(...fragment.paths);
    this.nodes.push(...fragment.nodes);
    this.edges.merge(fragment.edges);
    this._merge_keyed_lists(this.scores, fragment.scores);
    this.errors.push(...fragment.errors);
    return this;
  }

  _merge_keyed_lists(target, source) {
    Object.keys(source).forEach((k) => {
      const current = cmn.json_set_default_and_get(target, k, []);
      current.push(...source[k]);
    });
  }
}

class SummaryFragmentEdges {
  constructor(base, updates) {
    this.base = base || {};
    this.updates = updates || [];
  }

  is_empty() {
    return cmn.is_object_empty(this.base) && cmn.is_array_empty(this.updates);
  }

  merge(fragment_edges) {
    Object.keys(fragment_edges.base).forEach((eid) => {
      const current_edge = cmn.json_set_default_and_get(this.base, eid, new SummaryEdge(eid));
      current_edge.merge(fragment_edges.base[eid]);
    });

    this.updates.push(...fragment_edges.updates);
    return this;
  }
}

class MissingInforesError extends Error {
  constructor(infores) {
    super(`Missing infores: ${infores}`);
    this.infores = infores;
  }
}

class InvalidEdgeSourcesError extends Error {
  constructor(unknown_infores, no_primary_source) {
    const edges = [...unknown_infores, ...no_primary_source].map(({ edge }) => edge);
    super(`Edges with an invalid source: ${edges.join(', ')}`);
    this.unknown_infores = unknown_infores;
    this.no_primary_source = no_primary_source;
  }
}

class NodeBindingNotFoundError extends Error {
  constructor(query_node, node = null) {
    super(`Node binding not found for ${JSON.stringify(node ?? query_node)}`);
    this.query_node = query_node;
    this.node = node;
  }
}

function _make_fragment_config(knode_rules, kedge_rules, feature_config) {
  return {
    knode_rules: knode_rules,
    kedge_rules: kedge_rules,
    max_path_len: (2 * feature_config.max_hops) + 1,
    replace_indirect_edges: feature_config.replace_indirect_edges
  };
}

function _get_result_endpoints(result, start_key, end_key, kgraph) {
  const start = _flatten_binding(result, start_key, kgraph)[0];
  const ends = _flatten_binding(result, end_key, kgraph);
  return [start, ends];
}

function _flatten_binding(result, key, kgraph) {
  const endpoints = trapi.get_node_binding_ids(result, key);
  if (cmn.is_array_empty(endpoints)) {
    throw new NodeBindingNotFoundError(key);
  }
  return endpoints.map((endpoint) => {
    if (!trapi.has_knode(endpoint, kgraph)) {
      throw new NodeBindingNotFoundError(key, endpoint);
    }
    return endpoint;
  });
}

function _get_result_scoring_components(result) {
  const scoring_components = trapi.get_ordering_components(result);
  const normalized_score = trapi.get_normalized_score(result);
  cmn.json_set(scoring_components, 'normalized_score', normalized_score);
  return scoring_components;
}

function _make_knode_transform(nid, knode, knode_rules, context) {
  return {
    id: nid,
    transforms: knode_rules(knode, { ...context, source: { node: nid } })
  };
}

function _make_kedge_transform(eid, kedge, kedge_rules, context) {
  const edge_context = cmn.deep_copy(context);
  const source = trapi.get_primary_source(kedge);
  const provenance = bl.infores_to_provenance(source.infores);
  if (cmn.is_missing(provenance)) throw new MissingInforesError(source.infores);
  edge_context.infores = source.infores;
  edge_context.knowledge_level = _get_knowledge_level(kedge, provenance);
  return {
    id: eid,
    transforms: kedge_rules(kedge, edge_context)
  };
}

function _get_knowledge_level(kedge, provenance) {
  const agent_type = trapi.get_agent_type(kedge);
  if (agent_type === 'text_mining_agent') {
    return 'ml';
  }

  const kl = trapi.get_knowledge_level(kedge);
  if (kl === 'knowledge_assertion') {
    return 'trusted';
  } else if (kl === 'not_provided') {
    return 'unknown';
  } else if (kl !== null) {
    return 'inferred';
  }

  return provenance.knowledge_level;
}
