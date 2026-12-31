export { QueryStorePostgres };
import { pg, pgExec } from '../lib/postgres_preamble.mjs';
import * as cmn from '../lib/common.mjs';
import { Query } from '../models/Query.mjs';

class QueryStorePostgres {
  constructor(pool, config=null) {
    this.pool = pool ? pool : new pg.Pool(config);
  }

  async retrieveQueryById(id) {
    return this._retrieveQueryById(id);
  }

  async retrieveQueryByPk(pk) {
    return this._retrieveQueryById(pk, 'pk');
  }

  async createQuery(model) {
    let query = null;
    const res = await pgExec(this.pool, `
      INSERT INTO queries (pk, status, time_created, time_updated, deleted, metadata)
      VALUES ($1, $2, $3, $4, $5, $6)
      RETURNING *
    `, [model.pk, model.status, model.time_created, model.time_updated, model.deleted, model.metadata]);
    if (res.rows.length > 0) {
      query = new Query(res.rows[0]);
    }
    return query;
  }

  async updateQuery(model) {
    let query = null;
    const res = await pgExec(this.pool, `
      UPDATE queries
      SET status = $1,
          time_updated = $2,
          metadata = $3
      WHERE pk = $4
      RETURNING *
    `, [model.status, model.time_updated, model.metadata, model.pk]);
    if (res.rows.length > 0) {
      query = new Query(res.rows[0]);
    }
    return query;
  }

  async get_stale_queries() {
    const res = await pgExec(this.pool, `
      SELECT *
      FROM queries
      WHERE ${_sql_is_stale('queries')};`);
    return res.rows.map(row => new Query(row));
  }

  async delete_unowned_queries() {
    const res = await pgExec(this.pool, `
      DELETE FROM queries AS q
      WHERE q.time_created < NOW() - INTERVAL '30 days'
        AND NOT EXISTS (SELECT 1 FROM query_to_user AS qtu WHERE qtu.qid = q.id);`);
    return res.rowCount;
  }

  async time_out_queries() {
    const res = await pgExec(this.pool, `
      UPDATE queries
      SET
        status = 'error',
        time_updated = NOW(),
        metadata = COALESCE(metadata, '{}'::jsonb)
          || jsonb_build_object('error_details', jsonb_build_object('reason', $1::text))
      WHERE status = 'running'
        AND time_updated < NOW() - INTERVAL '5 minutes';`, [cmn.QUERY_ERROR_REASON.TIMEOUT]);
    return res.rowCount;
  }

  async get_query_ids_by_status(status, after_id, limit) {
    const res = await pgExec(this.pool, `
      SELECT id, pk
      FROM queries
      WHERE status = $1
        AND id > $2
      ORDER BY id
      LIMIT $3;`, [status, after_id, limit]);
    return res.rows;
  }

  async set_query_status(pks, from_status, to_status) {
    const res = await pgExec(this.pool, `
      UPDATE queries
      SET
        status = $3,
        time_updated = NOW()
      WHERE pk = ANY($1::uuid[])
        AND status = $2;`, [pks, from_status, to_status]);
    return res.rowCount;
  }

  async UNSAFE_update_stale_queries(queries) {
    const sql_values = [];
    const params = [];
    let p = 1;
    for (let query of queries) {
      query.time_updated = new Date();
      sql_values.push(`($${p++}::UUID, $${p++}, $${p++}::TIMESTAMPTZ, $${p++}::JSONB)`);
      params.push(query.pk, query.status, query.time_updated, query.metadata);
    }
    const res = await pgExec(this.pool, `
      UPDATE queries AS q
      SET
        status = v.status,
        time_updated = v.time_updated,
        metadata = v.metadata
      FROM (
        VALUES ${sql_values.join(",\n")}
      ) AS v(pk, status, time_updated, metadata)
      WHERE q.pk = v.pk
        AND ${_sql_is_stale('q')}`, params);
    return res.rowCount;
  }

  async _retrieveQueryById(id, idType = 'id') {
    let query = null;
    const res = await pgExec(this.pool, `SELECT * FROM queries WHERE ${idType} = $1`, [id]);
    if (res.rows.length > 0) {
      query = new Query(res.rows[0]);
    }
    return query;
  }
}

function _sql_is_stale(q) {
  return `${q}.status = 'running' AND ${q}.time_updated < NOW() - INTERVAL '2 minutes'`;
}
