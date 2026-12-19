export {
  SummaryEdge,
  SummaryEdgeCreationError
}

import assert from "node:assert";
import * as cmn from "../common.mjs";
import * as taglib from "../taglib.mjs";

class SummaryEdge {
  static REQUIRED_PROPERTIES = Object.freeze([
    'id',
    'aras',
    'is_root',
    'knowledge_level',
    'description',
    'subject',
    'object',
    'predicate',
    'predicate_url',
    'provenance',
    'publications',
    'metadata',
    'trials',
    'drug_labels',
    'tags'
  ]);

  static from_object(obj) {
    if (cmn.is_missing(obj) || typeof obj !== 'object') {
      throw new SummaryEdgeCreationError('SummaryEdge source must be an object');
    }
    cmn.require_defined(obj, SummaryEdgeCreationError, ...SummaryEdge.REQUIRED_PROPERTIES);
    const edge = new SummaryEdge(obj.id, obj.aras, obj.is_root);
    edge.knowledge_level = obj.knowledge_level;
    edge.description = obj.description;
    edge.subject = obj.subject;
    edge.object = obj.object;
    edge.predicate = obj.predicate;
    edge.predicate_url = obj.predicate_url;
    edge.predicate_rank = obj.predicate_rank ?? null;
    edge.provenance = obj.provenance;
    edge.publications = obj.publications;
    edge.metadata = obj.metadata;
    edge.trials = obj.trials;
    edge.drug_labels = obj.drug_labels;
    edge.source_time = obj.source_time ?? null;
    taglib.tags_from_raw_obj(edge, obj.tags);
    return edge;
  }

  constructor(id, aras, is_root) {
    this.id = id;
    this.aras = aras || [];
    this.is_root = is_root || false;
    this.knowledge_level = null;
    this.description = null;
    this.subject = null;
    this.object = null;
    this.predicate = null;
    this.predicate_url = null;
    this.predicate_rank = null;
    this.provenance = [];
    this.publications = {};
    this.metadata = null;
    this.trials = [];
    this.drug_labels = [];
    this.source_time = null;
    taglib.make_taggable(this);
  }

  is_inverted() {
    return this.metadata !== null
      && this.metadata.inverted_id !== null
  }

  merge(summary_edge) {
    assert.ok(this.id === summary_edge.id);
    if (summary_edge.metadata !== null) {
      if (this.metadata === null) {
        this.metadata = cmn.deep_copy(summary_edge.metadata);
      } else {
        this.metadata.edge_bindings.push(...summary_edge.metadata.edge_bindings);
      }
    }
    this.aras.push(...summary_edge.aras);
    this.is_root = this.is_root || summary_edge.is_root;
    this.description = this.description || summary_edge.description;
    this.knowledge_level = this.knowledge_level || summary_edge.knowledge_level;
    this.subject = this.subject || summary_edge.subject;
    this.predicate = this.predicate || summary_edge.predicate;
    this.object = this.object || summary_edge.object;
    this.predicate_url = this.predicate_url || summary_edge.predicate_url;
    this.predicate_rank = this.predicate_rank ?? summary_edge.predicate_rank ?? null;
    this.provenance.push(...summary_edge.provenance);
    this.trials.push(...summary_edge.trials);
    this.drug_labels.push(...summary_edge.drug_labels);
    Object.keys(summary_edge.publications).forEach((kl) => {
      if (!this.publications[kl]) {
        this.publications[kl] = [];
      }

      this.publications[kl].push(...summary_edge.publications[kl]);
    });
    return this
  }

  to_raw_obj() {
    return {
      id: this.id,
      aras: this.aras,
      is_root: this.is_root,
      knowledge_level: this.knowledge_level,
      description: this.description,
      subject: this.subject,
      object: this.object,
      predicate: this.predicate,
      predicate_url: this.predicate_url,
      predicate_rank: this.predicate_rank,
      provenance: this.provenance,
      publications: this.publications,
      metadata: this.metadata,
      trials: this.trials,
      drug_labels: this.drug_labels,
      source_time: this.source_time,
      tags: taglib.tags_to_raw_obj(this)
    };
  }
}

class SummaryEdgeCreationError extends Error {
  constructor(msg) {
    super(msg);
    this.name = 'SummaryEdgeCreationError';
  }
}
