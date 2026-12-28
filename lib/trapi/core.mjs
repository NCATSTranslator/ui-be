'use strict';
export {
  load_trapi,
  client_request_to_trapi_query,
  set_query_validation,
  get_pk,
  has_message,
  get_results,
  get_auxiliary_graphs,
  get_auxiliary_graph,
  get_auxiliary_graph_edges,
  get_edge_binding_ids,
  get_path_binding_ids,
  get_path_binding_edges,
  get_node_binding_ids,
  get_analyses,
  get_resource_id,
  get_analysis_score,
  is_pathfinder_analysis,
  get_ordering_components,
  get_normalized_score,
  get_kgraph,
  get_kedge,
  get_knode,
  has_knode,
  get_attrs,
  get_attr_id,
  get_attr_val,
  get_primary_source,
  get_subject,
  get_object,
  get_predicate,
  get_missing_kedge_properties,
  get_support_graphs,
  get_qualifiers,
  get_qualifier_id,
  get_qualifier_val,
  get_knowledge_level,
  get_agent_type,
  get_edge_type,
  message_to_query_type,
  message_to_endpoints,
  is_chemical_disease_query,
  is_gene_chemical_query,
  is_pathfinder_query,
  is_lookup_query,
  is_valid_query,
  AttributeIterator,
  _Query,
  _QNode,
  _QEdge,
  _QPath,
  _QGraph,
  EdgeBindingNotFoundError,
  AuxGraphNotFoundError,
  MissingPrimarySourceError,
  _InvalidQualifiersError,
  _MissingQueryGraphError,
  _MissingKnowledgeGraphError,
  CONSTANTS
}

import { default as hash } from 'hash-sum';
import * as cmn from '../common.mjs';
import * as bl from '../biolink-model.mjs';

// Set by configuration. They allow us to assign endpoints to a graph for path generation.
// Both the subject and object keys could be the start or end of a path, but will be consistent
// for a single query.
let SUBJECT_KEY = null;
let OBJECT_KEY = null;
let QUERY_VERSION = null;

/*
 * Load the TRAPI configuration. Must be called before using the module.
 */
function load_trapi(trapiConfig) {
  const query_version = trapiConfig.query_version;
  if (!Object.values(CONSTANTS.VERSION).includes(query_version)) {
    throw new RangeError(`Expected trapi query_version to be one of [1.6, 2.0], got: ${query_version}`);
  }
  SUBJECT_KEY = trapiConfig.query_subject_key
  OBJECT_KEY = trapiConfig.query_object_key
  QUERY_VERSION = query_version;
}

/*
 * Convert a request from the client to a TRAPI query for the ARS.
 *
 * @param {object} query - The query to convert.
 * @returns {object} - A TRAPI compliant message wth a query graph.
 */
function client_request_to_trapi_query(client_request) {
  const query = new _Query(client_request);
  if (is_chemical_disease_query(query.type)) {
    return _make_trapi_message(__disease_to_qgraph(query.curie));
  } else if (is_gene_chemical_query(query.type)) {
    return _make_trapi_message(__chemical_to_qgraph(query.curie, query.direction));
  } else if (_is_chemical_gene_query(query.type)) {
    return _make_trapi_message(__gene_to_qgraph(query.curie, query.direction));
  } else if (is_pathfinder_query(query.type)) {
    const subject = new _QNode(SUBJECT_KEY, query.subject.category, [query.subject.id]);
    const object = new _QNode(OBJECT_KEY, query.object.category, [query.object.id]);
    return _make_trapi_message(__make_pathfinder_query_graph(subject, object, query.constraint));
  } else if (is_lookup_query(query.type)) {
    if (cmn.is_missing(query.subject) || cmn.is_missing(query.subject.id)) {
      throw new TypeError(`Expected lookup query subject to have an id, got: ${JSON.stringify(query.subject)}`);
    }
    const subject = new _QNode(SUBJECT_KEY, query.subject.category, [query.subject.id]);
    const object = new _QNode(OBJECT_KEY, query.object.category);
    return _make_trapi_message(__make_lookup_query_graph(subject, object));
  }
  throw new RangeError(`Expected query type to be one of [drug, gene, chemical, pathfinder, lookup], got: ${query.type}`);

  function __make_smart_query_graph(subject, object, qedge) {
    const qnodes = {};
    qnodes[subject.binding] = subject;
    qnodes[object.binding] = object;
    const qedges = {};
    qedges[qedge.gen_binding()] = qedge;
    return new _QGraph(qnodes, qedges);
  }

  function __make_pathfinder_query_graph(subject, object, constraint) {
    const qnodes = {};
    qnodes[subject.binding] = subject;
    qnodes[object.binding] = object;
    const qpath = new _QPath(_QPath.gen_binding(), subject.binding, object.binding, constraint);
    const qpaths = {};
    qpaths[qpath.binding] = qpath;
    return new _QGraph(qnodes, qpaths, 'pathfinder');
  }

  function __make_lookup_query_graph(subject, object) {
    const predicate = bl.tag_biolink('related_to');
    const qedge = new _QEdge(subject, object, predicate, null, CONSTANTS.QGRAPH.LOOKUP);
    const qnodes = {};
    qnodes[subject.binding] = subject;
    qnodes[object.binding] = object;
    const qedges = {};
    qedges[qedge.gen_binding()] = qedge;
    return new _QGraph(qnodes, qedges);
  }

  function __make_gene_chemical_constraints(direction) {
    const qualifier_set = _make_qedge_qualifier_set([
      _make_qedge_predicate_qualifier(bl.tag_biolink('causes')),
      _make_qedge_aspect_qualifier('activity_or_abundance'),
      _make_qedge_direction_qualifier(direction)
    ]);
    return [qualifier_set];
  }

  function __disease_to_qgraph(disease_curie) {
    const subject = new _QNode(SUBJECT_KEY, 'ChemicalEntity');
    const object = new _QNode(OBJECT_KEY, 'Disease', [disease_curie]);
    const predicate = bl.tag_biolink('treats');
    const qedge = new _QEdge(subject, object, predicate);
    return __make_smart_query_graph(subject, object, qedge);
  }

  function __gene_to_qgraph(geneCurie, direction) {
    const subject = new _QNode(SUBJECT_KEY, 'ChemicalEntity');
    const object = new _QNode(OBJECT_KEY, 'Gene', [geneCurie]);
    const predicate = bl.tag_biolink('affects');
    const constraints = __make_gene_chemical_constraints(direction);
    const qedge = new _QEdge(subject, object, predicate, constraints);
    return __make_smart_query_graph(subject, object, qedge);
  }

  function __chemical_to_qgraph(chemicalCurie, direction) {
    const subject = new _QNode(SUBJECT_KEY, 'ChemicalEntity', [chemicalCurie]);
    const object = new _QNode(OBJECT_KEY, 'Gene');
    const predicate = bl.tag_biolink('affects');
    const constraints = __make_gene_chemical_constraints(direction);
    const qedge = new _QEdge(subject, object, predicate, constraints);
    return __make_smart_query_graph(subject, object, qedge);
  }
}

function set_query_validation(trapi_query, validate) {
  return cmn.json_set(trapi_query, 'validate', validate);
}

function get_pk(trapi_message) {
  return cmn.json_get(trapi_message, CONSTANTS.PRIMARY_KEY, false);
}

function has_message(trapi_response) {
  if (cmn.is_missing(trapi_response)) return false;
  const message = cmn.json_get(trapi_response, CONSTANTS.ROOT, null);
  return !cmn.is_missing(message);
}

function get_results(trapi_message) {
  return cmn.json_get_from_kpath(
    trapi_message,
    [CONSTANTS.ROOT, CONSTANTS.RESULTS.KEY],
    false);
}

function get_auxiliary_graphs(trapi_message) {
  return cmn.json_get_from_kpath(
    trapi_message,
    [CONSTANTS.ROOT, CONSTANTS.AGRAPH.KEY],
    false);
}

function get_auxiliary_graph(gid, graphs) {
  return cmn.json_get(graphs, gid, false);
}

function get_auxiliary_graph_edges(graph) {
  return cmn.json_get(graph, 'edges', []);
}

function get_edge_binding_ids(analysis) {
  return _flatten_binding_ids(cmn.json_get(analysis, 'edge_bindings', {}));
}

function get_node_binding_ids(result, qnode_key) {
  const binding = cmn.json_get_from_kpath(result, ['node_bindings', qnode_key], null);
  if (cmn.is_missing(binding)) return [];
  if (cmn.is_array(binding)) return _get_binding_ids_trapi_1_6(binding);
  return _get_node_binding_ids_trapi_2_0(binding);
}

function get_path_binding_ids(analysis) {
  return _flatten_binding_ids(cmn.json_get(analysis, 'path_bindings', {}));
}

function get_path_binding_edges(analysis, aux_graphs) {
  const path_ids = get_path_binding_ids(analysis);
  // Only the first bound auxiliary graph is used. In practice a pathfinder analysis binds exactly one,
  // which is why this works. TRAPI allows several, and any beyond the first would be ignored here.
  const path_graph = get_auxiliary_graph(path_ids[0], aux_graphs);
  return get_auxiliary_graph_edges(path_graph);
}

function get_analyses(result) {
  return cmn.json_get(result, 'analyses', []);
}

function get_resource_id(analysis) {
  return cmn.json_get(analysis, 'resource_id', false);
}

function get_analysis_score(analysis) {
  return cmn.json_get(analysis, 'score', 0.0);
}

function is_pathfinder_analysis(analysis) {
  const edge_ids = get_edge_binding_ids(analysis);
  return cmn.is_array_empty(edge_ids);
}

function get_ordering_components(result) {
  return cmn.json_get(
    result,
    'ordering_components',
    {confidence: 0, novelty: 0, clinical_evidence: 0}
  );
}

function get_normalized_score(result) {
  return cmn.json_get(result, 'normalized_score', 0);
}

function get_kgraph(trapi_message) {
  const kgraph = cmn.json_get_from_kpath(trapi_message, [CONSTANTS.ROOT, CONSTANTS.GRAPH.KEY], null);
  if (!cmn.is_missing(kgraph)) return kgraph;
  const results = get_results(trapi_message);
  if (!results || cmn.is_array_empty(results)) return {};
  throw new _MissingKnowledgeGraphError();
}

function get_kedge(edgeBinding, kgraph) {
  return _get_kgraph_element(edgeBinding, CONSTANTS.GRAPH.EDGES, kgraph);
}

function get_knode(nodeBinding, kgraph) {
  return _get_kgraph_element(nodeBinding, CONSTANTS.GRAPH.NODES, kgraph);
}

function has_knode(nodeBinding, kgraph) {
  return get_knode(nodeBinding, kgraph) !== null;
}

function get_attrs(graph_element) {
  return cmn.json_get(graph_element, CONSTANTS.GRAPH.ATTRIBUTES.KEY, []);
}

function get_attr_id(attr) {
  return cmn.json_get(attr, CONSTANTS.GRAPH.ATTRIBUTES.ID);
}

function get_attr_val(attr) {
  return cmn.json_get(attr, CONSTANTS.GRAPH.ATTRIBUTES.VALUE);
}


/* Gets the primary knowledge source from a TRAPI Graph Element.
 *
 * @param {string} sources - The key to extract from a Graph Element.
 *
 * @returns {function} - The extraction rule.
 */
function get_primary_source(graph_element) {
  const sources = cmn.json_get(graph_element, CONSTANTS.GRAPH.SOURCES.KEY, []);
  let primary_source = null;
  const aggregator_records = [];
  for (let s of sources) {
    const infores = cmn.json_get(s, CONSTANTS.GRAPH.SOURCES.ID, false);
    const role = cmn.json_get(s, CONSTANTS.GRAPH.SOURCES.ROLE, false);
    const records = cmn.json_get(s, CONSTANTS.GRAPH.SOURCES.URLS, null);
    if (role === undefined || infores === undefined) continue;
    if (role === CONSTANTS.GRAPH.SOURCES.PRIMARY && primary_source === null) {
      primary_source = {
        infores: bl.INFORES_ALIASES.get(infores) ?? infores,
        records: cmn.is_missing(records) ? [] : records
      };
    } else if (role === CONSTANTS.GRAPH.SOURCES.AGGREGATOR && !cmn.is_missing(records)) {
      aggregator_records.push(...records);
    }
  }
  if (primary_source === null) {
    throw new MissingPrimarySourceError();
  }
  if (cmn.is_array_empty(primary_source.records) && !cmn.is_array_empty(aggregator_records)) {
    primary_source.records.push(aggregator_records[0]);
  }
  return primary_source;
}

function get_subject(kedge) {
  return cmn.json_get(kedge, CONSTANTS.GRAPH.EDGE.SUBJECT);
}

function get_object(kedge) {
  return cmn.json_get(kedge, CONSTANTS.GRAPH.EDGE.OBJECT);
}

function get_predicate(kedge) {
  return cmn.json_get(kedge, CONSTANTS.GRAPH.EDGE.PREDICATE);
}

function get_missing_kedge_properties(kedge) {
  return [CONSTANTS.GRAPH.EDGE.SUBJECT, CONSTANTS.GRAPH.EDGE.PREDICATE, CONSTANTS.GRAPH.EDGE.OBJECT]
    .filter((key) => cmn.is_missing(cmn.json_get(kedge, key, null)));
}

function get_support_graphs(kedge) {
  return _get_graph_element_attr_val(kedge, bl.tag_biolink('support_graphs'), []);
}

function get_qualifiers(kedge) {
  const qualifiers = cmn.json_get(kedge, CONSTANTS.GRAPH.EDGE.QUALIFIER.KEY, []);
  if (!cmn.is_array(qualifiers)) {
    throw new _InvalidQualifiersError(kedge);
  }
  return qualifiers;
}

function get_qualifier_id(qualifier) {
  return cmn.json_get(qualifier, CONSTANTS.GRAPH.EDGE.QUALIFIER.ID, false);
}

function get_qualifier_val(qualifier) {
  return cmn.json_get(qualifier, CONSTANTS.GRAPH.EDGE.QUALIFIER.VALUE);
}

/* Gets the knowledge level from a TRAPI Knowledge Edge.
 *
 * @param {object} kedge - An edge from the Knowledge Graph to extract the knowledge level from.
 *
 * @returns {string} - The knowledge level.
 */
function get_knowledge_level(kedge) {
  const knowledge_level = _get_knowledge_level_trapi_2_0(kedge);
  if (!cmn.is_missing(knowledge_level)) return knowledge_level;
  return _get_knowledge_level_trapi_1_6(kedge);
}

/* Gets the agent type from a TRAPI Knowledge Edge.
 *
 * @param {object} kedge - An edge from the Knowledge Graph to extract the agent type from.
 *
 * @returns {string} - The agent type.
 */
function get_agent_type(kedge) {
  const agent_type = _get_agent_type_trapi_2_0(kedge);
  if (!cmn.is_missing(agent_type)) return agent_type;
  return _get_agent_type_trapi_1_6(kedge);
}

function get_edge_type(kedge) {
  const support_graphs = get_support_graphs(kedge);
  if (cmn.is_array_empty(support_graphs)) return CONSTANTS.GRAPH.EDGE.TYPE.DIRECT;
  return CONSTANTS.GRAPH.EDGE.TYPE.INDIRECT;
}


/*
 * Determine the query template type based on the TRAPI message.
 *
 * @param {object} message - The message to determine the query template from.
 *
 * @returns {number} - The query type. See CONSTANTS.QGRAPH.TEMPLATE.
 */
function message_to_query_type(message) {
  const qgraph = _QGraph.from_trapi(_get_query_graph(message));
  return qgraph.get_type();
}

/*
 * Determine which keys correspond to the start and end points of all graphs.
 *
 * @param {object} message - The message to determine the start and end keys from.
 *
 * @returns {string[]} - The keys corresponding to the start and end points.
 */
function message_to_endpoints(message) {
  if (SUBJECT_KEY === null || OBJECT_KEY === null) throw new cmn.DeveloperError('lib/trapi/core.mjs', 'message_to_endpoints', `SUBJECT_KEY (${SUBJECT_KEY}) and OBJECT_KEY (${OBJECT_KEY}) must be configured`);
  const qgraph = _QGraph.from_trapi(_get_query_graph(message));
  const query_type = qgraph.get_type();
  if (query_type === CONSTANTS.QGRAPH.TEMPLATE.GENE_CHEMICAL
      || query_type === CONSTANTS.QGRAPH.TEMPLATE.LOOKUP) {
    return [OBJECT_KEY, SUBJECT_KEY];
  }
  return [SUBJECT_KEY, OBJECT_KEY];
}

function is_chemical_disease_query(query_type) {
  return query_type === CONSTANTS.QGRAPH.TEMPLATE.CHEMICAL_DISEASE;
}

function is_gene_chemical_query(query_type) {
  return query_type === CONSTANTS.QGRAPH.TEMPLATE.GENE_CHEMICAL;
}

function is_pathfinder_query(query_type) {
  return query_type === CONSTANTS.QGRAPH.TEMPLATE.PATHFINDER;
}

function is_lookup_query(query_type) {
  return query_type === CONSTANTS.QGRAPH.TEMPLATE.LOOKUP;
}

function is_valid_query(query_type) {
  return Object.values(CONSTANTS.QGRAPH.TEMPLATE).includes(query_type);
}

class AttributeIterator {
  constructor(graph_element) {
    const attrs = cmn.is_missing(graph_element) ? [] : get_attrs(graph_element);
    if (_has_no_attrs(attrs)) {
      this._attrs = [];
    } else {
      this._attrs = attrs;
    }
    this._index = 0;
  }

  has_next() {
    return this._index < this._attrs.length;
  }

  next() {
    if (!this.has_next()) throw RangeError('next() called on invalid AttributeIterator');
    const current = this._attrs[this._index];
    this._index += 1;
    return current;
  }

  find_one(search_ids, sentinel = null) {
    search_ids = cmn.coerce_array(search_ids);
    while (this.has_next()) {
      const attr = this.next();
      if (search_ids.includes(get_attr_id(attr))) {
        return attr;
      }
    }
    return sentinel
  }

  find_all(search_ids, sentinel = null) {
    search_ids = cmn.coerce_array(search_ids);
    const result = [];
    while (this.has_next()) {
      const attr = this.find_one(search_ids, sentinel);
      if (attr === sentinel) break;
      result.push(attr);
    }
    return result;
  }
}

class EdgeBindingNotFoundError extends Error {
  constructor(edge_binding) {
    super(`Edge binding not found for ${JSON.stringify(edge_binding)}`);
    this.edge_binding = edge_binding;
  }
}

class AuxGraphNotFoundError extends Error {
  constructor(aux_graph_binding) {
    super(`Auxiliary Graph binding not found for ${JSON.stringify(aux_graph_binding)}`);
    this.aux_graph_binding = aux_graph_binding;
  }
}

class MissingPrimarySourceError extends Error {
  constructor() {
    super('No primary knowledge source found');
  }
}

const CONSTANTS = Object.freeze({
  ROOT: 'message',
  PRIMARY_KEY: 'pk',
  VERSION: {
    TRAPI_1_6: '1.6',
    TRAPI_2_0: '2.0'
  },
  QGRAPH: {
    KEY: 'query_graph',
    INFERRED: 'inferred',
    LOOKUP: 'lookup',
    TEMPLATE: {
      CHEMICAL_GENE: 0,
      CHEMICAL_DISEASE: 1,
      GENE_CHEMICAL: 2,
      PATHFINDER: 3,
      LOOKUP: 4
    },
    NODES: 'nodes',
    EDGES: 'edges',
    EDGE: {
      SUBJECT: 'subject',
      OBJECT: 'object',
      PREDICATES: 'predicates',
      QUERY_MODE: 'knowledge_type',
      CONSTRAINTS: {
        KEY: 'constraints',
        QUALIFIERS: 'qualifiers',
        TRAPI_1_6: {
          KEY: 'qualifier_constraints',
          SET: 'qualifier_set',
          ID: 'qualifier_type_id',
          VALUE: 'qualifier_value'
        }
      }
    }
  },
  GRAPH: {
    KEY: 'knowledge_graph',
    NODES: 'nodes',
    EDGES: 'edges',
    NODE: {
      NAME: 'name',
      CATEGORIES: 'categories'
    },
    EDGE: {
      SUBJECT: 'subject',
      OBJECT: 'object',
      PREDICATE: 'predicate',
      KNOWLEDGE_LEVEL: 'knowledge_level',
      AGENT_TYPE: 'agent_type',
      TYPE: {
        DIRECT: 'direct',
        INDIRECT: 'indirect'
      },
      QUALIFIER: {
        KEY: 'qualifiers',
        ID: 'qualifier_type_id',
        VALUE: 'qualifier_value'
      }
    },
    ATTRIBUTES: {
      KEY: 'attributes',
      ID: 'attribute_type_id',
      VALUE: 'value'
    },
    SOURCES: {
      KEY: 'sources',
      ID: 'resource_id',
      ROLE: 'resource_role',
      PRIMARY: 'primary_knowledge_source',
      AGGREGATOR: 'aggregator_knowledge_source',
      URLS: 'source_record_urls'
    }
  },
  AGRAPH: {
    KEY: 'auxiliary_graphs'
  },
  RESULTS: {
    KEY: 'results',
  },
  ATTRIBUTES: {
    ID: {
      PUBLICATIONS: 'publications',
      SUPPORTING_TEXT: 'supporting_text',
      SUPPORTING_TRIALS: 'supporting_trials'
    }
  }
});

function _flatten_binding_ids(bindings) {
  const bindings_per_key = Object.values(bindings);
  return bindings_per_key.flatMap(binding => {
    return _get_binding_ids(binding);
  });
}

function _get_binding_ids(binding) {
  if (cmn.is_array(binding)) return _get_binding_ids_trapi_1_6(binding);
  return _get_binding_ids_trapi_2_0(binding);
}

function _get_binding_ids_trapi_2_0(binding) {
  return cmn.json_get(binding, 'ids');
}

function _get_binding_ids_trapi_1_6(binding) {
  return binding.map(entry => cmn.json_get(entry, 'id'));
}

function _get_node_binding_ids_trapi_2_0(binding) {
  const node_ids = cmn.json_get(binding, 'ids', []);
  if (!cmn.is_array(node_ids)) return [];
  return node_ids;
}

function _get_kgraph_element(binding, type, kgraph) {
  return cmn.json_get(cmn.json_get(kgraph, type, {}), binding, null);
}

function _get_graph_element_attr_val(graph_element, id, default_value = null) {
  const attr_itr = new AttributeIterator(graph_element);
  const attr = attr_itr.find_one(id);
  if (attr === null) return default_value;
  return get_attr_val(attr);
}

function _get_knowledge_level_trapi_2_0(kedge) {
  return cmn.json_get(kedge, CONSTANTS.GRAPH.EDGE.KNOWLEDGE_LEVEL, null);
}

function _get_knowledge_level_trapi_1_6(kedge) {
  return _get_graph_element_attr_val(kedge, bl.tag_biolink('knowledge_level'));
}

function _get_agent_type_trapi_2_0(kedge) {
  return cmn.json_get(kedge, CONSTANTS.GRAPH.EDGE.AGENT_TYPE, null);
}

function _get_agent_type_trapi_1_6(kedge) {
  return _get_graph_element_attr_val(kedge, bl.tag_biolink('agent_type'));
}

function _get_qedge_qualifier_constraints_trapi_2_0(trapi_qedge) {
  const trapi_constraints = cmn.json_get(trapi_qedge, CONSTANTS.QGRAPH.EDGE.CONSTRAINTS.KEY, {});
  return cmn.json_get(trapi_constraints, CONSTANTS.QGRAPH.EDGE.CONSTRAINTS.QUALIFIERS, []);
}

function _get_qedge_qualifier_constraints_trapi_1_6(trapi_qedge) {
  const keys = CONSTANTS.QGRAPH.EDGE.CONSTRAINTS.TRAPI_1_6;
  const trapi_constraints = cmn.json_get(trapi_qedge, keys.KEY, null);
  if (cmn.is_missing(trapi_constraints)) return [];
  return trapi_constraints.map(constraint => {
    const qualifiers = cmn.json_get(constraint, keys.SET).map(qualifier => {
      return [cmn.json_get(qualifier, keys.ID), cmn.json_get(qualifier, keys.VALUE)];
    });
    return _make_qedge_qualifier_set(qualifiers);
  });
}

function _make_qedge_qualifier_constraints_trapi_1_6(constraints) {
  const keys = CONSTANTS.QGRAPH.EDGE.CONSTRAINTS.TRAPI_1_6;
  return constraints.map(qualifier_set => {
    const qualifiers = Object.entries(qualifier_set).map(([id, value]) => {
      return { [keys.ID]: id, [keys.VALUE]: value };
    });
    return { [keys.SET]: qualifiers };
  });
}

function _get_qpath_intermediate_categories_trapi_2_0(trapi_constraint) {
  return cmn.json_get(trapi_constraint, 'required_intermediate_categories', null);
}

function _get_qpath_intermediate_categories_trapi_1_6(trapi_constraint) {
  return cmn.json_get(trapi_constraint, 'intermediate_categories', []);
}

function _has_no_attrs(attrs) {
  return cmn.is_missing(attrs) || cmn.is_array_empty(attrs);
}

function _is_chemical_gene_query(query_type) {
  return query_type === CONSTANTS.QGRAPH.TEMPLATE.CHEMICAL_GENE;
}

/*
 * Create a TRAPI message from a query graph and knowledge graph.
 *
 * @param {object} queryGraph? - Optional. The query graph to include in the message.
 * @param {object} knowledgeGraph? - Optional. The knowledge graph to include in the message.
 *
 * @returns {object} - A TRAPI compliant message.
 */
function _make_trapi_message(qgraph, kgraph) {
  if (!(qgraph instanceof _QGraph)) {
    throw new cmn.DeveloperError('lib/trapi/core.mjs', '_make_trapi_message', `qgraph is not an instance of _QGraph\n  Got: ${qgraph}`);
  }
  const message = {
    query_graph: qgraph.to_trapi(),
  };
  if (!cmn.is_missing(kgraph)) {
    message.knowledge_graph = kgraph;
  }
  const trapi_message = { [CONSTANTS.ROOT]: message };
  return trapi_message;
}

/* Convert a query type sent from the client to a query template.
 *
 * @param {string} query_type - The query type from the client.
 *
 * @returns {number} - The query template. See CONSTANTS.QGRAPH.TEMPLATE.
 */
function _query_template_to_type(query_type) {
  switch (query_type) {
    case 'drug':
      return CONSTANTS.QGRAPH.TEMPLATE.CHEMICAL_DISEASE;
    case 'gene':
      return CONSTANTS.QGRAPH.TEMPLATE.GENE_CHEMICAL;
    case 'chemical':
      return CONSTANTS.QGRAPH.TEMPLATE.CHEMICAL_GENE;
    case 'pathfinder':
      return CONSTANTS.QGRAPH.TEMPLATE.PATHFINDER;
    case 'lookup':
      return CONSTANTS.QGRAPH.TEMPLATE.LOOKUP;
    default:
      throw new RangeError(`Expected query type to be one of [drug, gene, chemical, pathfinder, lookup], got: ${query_type}`);
  }
}

function _get_query_graph(trapi_message) {
  const qgraph = cmn.json_get_from_kpath(trapi_message, [CONSTANTS.ROOT, CONSTANTS.QGRAPH.KEY], null);
  if (cmn.is_missing(qgraph)) throw new _MissingQueryGraphError(trapi_message);
  return qgraph;
}

class _Query {
  constructor(client_request) {
    if (!cmn.is_object(client_request)) {
      throw new TypeError(`Expected client_request to be type object, got: ${client_request}`);
    }

    this.type = _query_template_to_type(cmn.json_get(client_request, 'type', null));
    this.curie = cmn.json_get(client_request, 'curie', null);
    this.direction = cmn.json_get(client_request, 'direction', null);

    // TODO: This is only for pathfinder, we need to fix this
    this.subject = cmn.json_get(client_request, 'subject', null);
    this.object = cmn.json_get(client_request, 'object', null);
    this.constraint = cmn.json_get(client_request, 'constraint', null);
  }
}

class _QNode {
  constructor(binding, category, curies) {
    if (!category) throw new TypeError(`Expected category to be a string, got: ${category}`);
    this.categories = [bl.tag_biolink(category)];
    if (curies && !cmn.is_array_empty(curies)) {
      this.ids = curies;
    }

    this.binding = binding;
  }

  to_trapi() {
    const trapi_qnode = {};
    if (this.ids !== undefined) {
      trapi_qnode.ids = this.ids;
    }
    trapi_qnode.categories = this.categories;
    return trapi_qnode;
  }

  static from_trapi(binding, trapi_qnode) {
    const category = cmn.json_get(trapi_qnode, 'categories')[0];
    const curies = cmn.json_get(trapi_qnode, 'ids', []);
    return new _QNode(binding, category, curies);
  }
}

class _QEdge {
  constructor(subject, object, predicate, constraints, query_mode = CONSTANTS.QGRAPH.INFERRED) {
    this.subject = subject;
    this.object = object;
    this.predicates = [bl.tag_biolink(predicate)];
    this.query_mode = query_mode;
    if (constraints && !cmn.is_array_empty(constraints)) {
      this.set_constraints(constraints);
    }
  }

  to_trapi() {
    const trapi = {};
    trapi[CONSTANTS.QGRAPH.EDGE.SUBJECT] = this.subject.binding;
    trapi[CONSTANTS.QGRAPH.EDGE.OBJECT] = this.object.binding;
    trapi[CONSTANTS.QGRAPH.EDGE.PREDICATES] = this.predicates;
    const constraints = this.get_constraints();
    if (!cmn.is_missing(constraints)) {
      if (QUERY_VERSION === CONSTANTS.VERSION.TRAPI_1_6) {
        trapi[CONSTANTS.QGRAPH.EDGE.CONSTRAINTS.TRAPI_1_6.KEY] = _make_qedge_qualifier_constraints_trapi_1_6(constraints);
      } else {
        trapi[CONSTANTS.QGRAPH.EDGE.CONSTRAINTS.KEY] = {
          [CONSTANTS.QGRAPH.EDGE.CONSTRAINTS.QUALIFIERS]: constraints
        };
      }
    }
    trapi[CONSTANTS.QGRAPH.EDGE.QUERY_MODE] = this.query_mode;
    return trapi;
  }

  static from_trapi(trapi_qedge, qnodes) {
    const subject = get_subject(trapi_qedge);
    const object = get_object(trapi_qedge);
    const predicate = cmn.json_get(trapi_qedge, 'predicates')[0];
    // Only support qualifier constraints right now.
    let constraints = _get_qedge_qualifier_constraints_trapi_2_0(trapi_qedge);
    if (cmn.is_array_empty(constraints)) {
      constraints = _get_qedge_qualifier_constraints_trapi_1_6(trapi_qedge);
    }
    const query_mode = cmn.json_get(trapi_qedge, CONSTANTS.QGRAPH.EDGE.QUERY_MODE, CONSTANTS.QGRAPH.LOOKUP);

    return new _QEdge(qnodes[subject], qnodes[object], predicate, constraints, query_mode);
  }

  // Knowledge type is used everywhere in Translator and can mean different things depending on context. In the context of
  // a query edge it can have two values:
  //   1. 'lookup' - The edge will be directly queried from a knowledge graph.
  //   2. 'inferred' - The reasoners are allowed to infer an edge based on combinations of other edges.
  // Right now this essentially chooses between two different "query modes": lookup and creative. In the future a query could
  // have a mix of types.

  // TODO: The TRAPI spec seems to allow for more than one qualifier set. What does that mean?
  get_constraints() {
    return this.qualifier_constraints;
  }

  set_constraints(constraints) {
    this.qualifier_constraints = constraints;
    return this.qualifier_constraints;
  }

  gen_binding() {
    return hash([this.subject, this.object, this.predicates[0]]);
  }
}

function _make_qedge_qualifier_set(qualifiers) {
  return Object.fromEntries(qualifiers);
}

function _make_qedge_aspect_qualifier(aspect) {
  return [bl.tag_biolink(bl.QUALIFIERS.OBJECT.ASPECT), aspect];
}

function _make_qedge_direction_qualifier(direction) {
  return [bl.tag_biolink(bl.QUALIFIERS.OBJECT.DIRECTION), direction];
}

function _make_qedge_predicate_qualifier(pred) {
  return [bl.tag_biolink(bl.QUALIFIERS.QUALIFIED_PREDICATE), pred];
}

class _QPath {
  constructor(binding, subject, object, constraint) {
    this.binding = binding;
    this.subject = subject;
    this.object = object;
    this.constraint = constraint;
  }

  to_trapi() {
    const trapi =  {
      "subject": this.subject,
      "object": this.object,
    };
    if (this.constraint !== null) {
      if (QUERY_VERSION === CONSTANTS.VERSION.TRAPI_1_6) {
        trapi["constraints"] = [{ "intermediate_categories": [this.constraint] }];
      } else {
        trapi["constraints"] = [{ "required_intermediate_categories": [this.constraint] }]
      }
    }
    return trapi;
  }

  static from_trapi(binding, trapi_qpath) {
    const subject = cmn.json_get(trapi_qpath, 'subject');
    const object = cmn.json_get(trapi_qpath, 'object');
    let constraint = null;
    const constraints = cmn.json_get(trapi_qpath, 'constraints', []);
    for (const trapi_constraint of constraints) {
      let categories = _get_qpath_intermediate_categories_trapi_2_0(trapi_constraint);
      if (cmn.is_missing(categories)) {
        categories = _get_qpath_intermediate_categories_trapi_1_6(trapi_constraint);
      }
      if (!cmn.is_array_empty(categories)) {
        constraint = categories[0];
        break;
      }
    }
    return new _QPath(binding, subject, object, constraint);
  }

  static gen_binding() {
    return 'p0'; // TODO: Do something else maybe?
  }
}

class _QGraph {
  constructor(qnodes = {}, qconnections = {}, query_type = 'standard') {
    this.qnodes = qnodes;
    this.qconnections = qconnections;
    this._query_type = query_type;
  }

  to_trapi() {
    let connection_key = null;
    if (this._query_type === 'standard') {
      connection_key = 'edges';
    } else if (this._query_type === 'pathfinder') {
      connection_key = 'paths';
    } else {
      throw Error() // TODO: Fix this
    }

    const nodes = {};
    Object.keys(this.qnodes).forEach((binding) => {
      nodes[binding] = this.qnodes[binding].to_trapi();
    });
    const connections = {};
    Object.keys(this.qconnections).forEach((binding) => {
      connections[binding] = this.qconnections[binding].to_trapi();
    });

    const trapi_qgraph = { 'nodes': nodes };
    trapi_qgraph[connection_key] = connections;
    return trapi_qgraph;
  }

  static from_trapi(trapi_qgraph) {
    const qgraph = new _QGraph();
    const nodes = cmn.json_get(trapi_qgraph, 'nodes');
    for (const [binding, node] of Object.entries(nodes)) {
      qgraph.qnodes[binding] = _QNode.from_trapi(binding, node);
    }
    const edges = cmn.json_get(trapi_qgraph, 'edges', null);
    const paths = cmn.json_get(trapi_qgraph, 'paths', null);
    if (edges !== null && paths === null) {
      for (const [binding, edge] of Object.entries(edges)) {
        qgraph.qconnections[binding] = _QEdge.from_trapi(edge, qgraph.qnodes);
      }
    } else if (edges === null && paths !== null) {
      for (const [binding, path] of Object.entries(paths)) {
        qgraph.qconnections[binding] = _QPath.from_trapi(binding, path);
      }
      qgraph._query_type = 'pathfinder';
    } else {
      throw Error(`Error from lib/trapi/core.mjs in from _QGraph.from_trapi:\n  There must be exactly one non-null entry for properties edges and paths\n  Got: ${JSON.stringify(trapi_qgraph)}`);
    }
    return qgraph;
  }

  get_type() {
    if (this._query_type === 'pathfinder') return CONSTANTS.QGRAPH.TEMPLATE.PATHFINDER;
    if (this._is_lookup()) return CONSTANTS.QGRAPH.TEMPLATE.LOOKUP;
    let [start, end] = [SUBJECT_KEY, OBJECT_KEY];
    const start_is_object = this.qnodes[SUBJECT_KEY].ids ?? null;
    if (start_is_object !== null) {
      [start, end] = [OBJECT_KEY, SUBJECT_KEY];
    }
    const start_category = this.qnodes[start].categories[0];
    const end_category = this.qnodes[end].categories[0];
    if (start_category === bl.tag_biolink('ChemicalEntity')
        && end_category === bl.tag_biolink('Gene')) {
      return CONSTANTS.QGRAPH.TEMPLATE.CHEMICAL_GENE;
    } else if (start_category === bl.tag_biolink('ChemicalEntity')
        && end_category === bl.tag_biolink('Disease')) {
      return CONSTANTS.QGRAPH.TEMPLATE.CHEMICAL_DISEASE;
    } else if (start_category === bl.tag_biolink('Gene')
        && end_category === bl.tag_biolink('ChemicalEntity')) {
      return CONSTANTS.QGRAPH.TEMPLATE.GENE_CHEMICAL;
    }
    throw new RangeError(`Unsupported query graph template: ${start_category} -> ${end_category}`);
  }

  _is_lookup() {
    const qedge = Object.values(this.qconnections)[0];
    return qedge.query_mode === CONSTANTS.QGRAPH.LOOKUP;
  }
}

class _InvalidQualifiersError extends Error {
  constructor(kedge) {
    super(`Invalid qualifiers in knowledge edge: ${JSON.stringify(kedge)}`);
  }
}

class _MissingQueryGraphError extends Error {
  constructor(message) {
    super(`No query graph in ${JSON.stringify(message)}`);
  }
}

class _MissingKnowledgeGraphError extends Error {
  constructor() {
    super('Message has results but no knowledge graph');
  }
}
