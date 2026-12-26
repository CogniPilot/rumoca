import assert from 'node:assert/strict';
import {mkdtempSync, readFileSync, rmSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import test from 'node:test';
import {checkSessions} from '../session-matrix.mjs';

test('session reports count every rejection, including strings thrown by Wasm', async t => {
  const directory = mkdtempSync(join(tmpdir(), 'rumoca-session-report-'));
  t.after(() => rmSync(directory, {recursive:true, force:true}));
  const report = join(directory, 'status.json');
  const failures = ['incompatible schema', new Error('missing output'), null, ''];
  const sites = [...failures, true].map((test, id) => ({name:'scene-' + id, id, test}));
  const run = checkSessions(sites, {jobs:2, report}, value => {
    if (value !== true) throw value;
    return {time:0.02, outputs:7};
  });
  await assert.rejects(run, {actual:failures.length, expected:0});
  const {pending, entries} = JSON.parse(readFileSync(report, 'utf8'));
  assert.equal(pending, 0);
  assert.equal(entries[0].error, 'incompatible schema');
  assert.equal(entries[1].error, 'missing output');
  assert(entries.slice(0, -1).every(row => row.error));
  assert.deepEqual(entries.at(-1), {id:4, time:0.02, outputs:7});
});
