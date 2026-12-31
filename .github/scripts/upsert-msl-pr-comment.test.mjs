import assert from 'node:assert/strict';
import { test } from 'node:test';
import upsert from './upsert-msl-pr-comment.cjs';

const marker = '<!-- rumoca-msl-quality-summary -->';
const context = { serverUrl: 'https://github.com', repo: { owner: 'owner', repo: 'repo' }, runId: 7 };
const rows = (count, prefix = 'Model') => [
  '<!-- rumoca-msl-slower-rows -->',
  '| Model | Speedup |',
  '|---|---|',
  ...Array.from({ length: count }, (_, i) => `| ${prefix}${i} | 0.42 |`),
  '<!-- /rumoca-msl-slower-rows -->',
].join('\n');

async function publish(body, { previous = [], fallback } = {}) {
  const issues = {
    createComment: async comment => { issues.created = comment; },
    updateComment: async comment => { issues.updated = comment; },
  };
  const github = { rest: { issues }, paginate: async () => previous };
  await upsert({ github, context, body, fallback, issueNumber: 8 });
  return issues;
}

test('ordinary MSL comments keep all slower models, including rows after ten', async () => {
  const body = [marker, '##### Simulation (46 slower)', rows(46)].join('\n');
  assert.equal((await publish(body)).created.body, body);
});

test('oversized MSL comments keep counts and point to the full tables for this run', async () => {
  const body = [marker, 'vs main', '##### Total (2 slower)', rows(2),
    '##### Simulation (500 slower)', '500 model(s): Rumoca engine cranelift',
    rows(500, 'Modelica.' + 'Subsystem.'.repeat(12)),
    '#### Additional Artifacts'].join('\n');
  const previous = [{ user: { type: 'Bot' }, id: 9, body: marker }];
  const { updated } = await publish(body, { previous });
  assert.equal(updated.comment_id, 9);
  assert.ok(updated.body.length < 60_000);
  assert.ok(updated.body.includes(rows(2)));
  for (const text of [marker, 'vs main', 'Total (2 slower)', 'Simulation (500 slower)',
    '500 model(s): Rumoca engine cranelift', 'msl_pr_comment.md',
    'https://github.com/owner/repo/actions/runs/7', '#### Additional Artifacts']) {
    assert.ok(updated.body.includes(text), text);
  }
});

test('the upstream failure summary is kept if the rest of the report is still too large', async () => {
  const fallback = marker + '\nCurrent CI run failed.';
  const body = marker + 'x'.repeat(60_000);
  assert.equal((await publish(body, { fallback })).created.body, fallback);
  assert.ok((await publish(body)).created.body.includes('msl_pr_comment.md'));
  await assert.rejects(publish(body, { fallback: 'unmarked' }), /missing/);
});
