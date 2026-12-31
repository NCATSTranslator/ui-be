export { test_user_projects }

import * as ast from 'node:assert';
import { UserAPIController } from '../controllers/UserAPIController.mjs';

async function test_update_projects_database_failure_is_a_server_error() {
  const logged = [];
  const user_service = {
    async getUserSavesByUid() { throw new Error('connection refused'); }
  };
  const controller = new UserAPIController({}, user_service, null);
  const res = {
    code: null,
    body: null,
    status(code) { this.code = code; return this; },
    json(body) { this.body = body; return this; }
  };
  await controller.update_user_projects({
    body: [{ id: 5, title: 'renamed' }],
    query: {},
    sessionData: { user: { id: 'u1' } },
    log: { error(fields, message) { logged.push(message); } }
  }, res);

  ast.strictEqual(res.code, 500, 'a failed project fetch must be a server error');
  ast.deepStrictEqual(res.body, { status: 'error', data: 'Failed to fetch projects from the database' },
    'a failed project fetch must report the fetch failure');
  ast.deepStrictEqual(logged, ['internal_server_error'], 'a failed project fetch must be logged on the request');
}

async function test_user_projects() {
  await test_update_projects_database_failure_is_a_server_error();
}
