import assert from 'node:assert/strict';
import { readdirSync, readFileSync } from 'node:fs';
import test from 'node:test';

const workflows = new URL('../workflows/', import.meta.url);
const ci = readFileSync(new URL('ci.yml', workflows), 'utf8');

// The jobs of ci.yml, each with its own text up to the next job.
function jobs(text) {
  const body = text.slice(text.indexOf('\njobs:\n') + '\njobs:\n'.length);
  return body
    .split(/^(?=  [A-Za-z0-9_-]+:\n)/m)
    .filter(part => /^  [A-Za-z0-9_-]+:\n/.test(part))
    .map(part => ({ name: part.slice(2, part.indexOf(':')), text: part }));
}

test('the Actions list holds the PR and scheduled workflows, no helpers', () => {
  // Helpers fired after CI or on branch deletion add an Actions entry per run;
  // their work now happens inside CI. msl-pr-comment is the fork-PR comment
  // publisher, the one workflow that needs a write token a fork's CI lacks.
  const names = readdirSync(workflows).filter(name => /\.ya?ml$/.test(name)).sort();
  assert.deepEqual(names, ['ci.yml', 'msl-pr-comment.yml', 'nightly.yml']);
});

test('closing a PR triggers CI so its concurrency group cancels the PR runs', () => {
  const trigger = ci.slice(ci.indexOf('  pull_request:\n'), ci.indexOf('  workflow_dispatch:\n'));
  assert.match(trigger, /branches: \['main'\]/);
  assert.match(trigger, /types: \[opened, synchronize, reopened, closed\]/);
  // Main pushes keep their own group per commit and are never cancelled.
  assert.match(ci, /group: \$\{\{ github\.workflow \}\}-\$\{\{ .*github\.head_ref \|\| format\('\{0\}-\{1\}', github\.ref_name, github\.sha\) \}\}/);
  assert.match(ci, /cancel-in-progress: \$\{\{ github\.event_name != 'push' \|\| github\.ref != 'refs\/heads\/main' \}\}/);
});

test('every CI job is skipped for the PR-closed event', () => {
  const all = jobs(ci);
  assert.ok(all.length > 20, `expected the CI jobs, found ${all.length}`);
  for (const job of all) {
    const gate = job.text.match(/^    if: (>-\n(?:      .*\n)+|.*\n)/m);
    assert.ok(gate, `${job.name} has no if: gate`);
    const condition = gate[1].replace(/\s+/g, ' ').trim().replace(/^>- /, '');
    const head = condition.match(/^(\$\{\{ always\(\) && )?github\.event\.action != 'closed'(.*?)( \}\})?$/);
    assert.ok(head, `${job.name} gate does not start with the closed check: ${condition}`);
    // The closed check is a top-level conjunct: whatever follows it is either
    // a parenthesized condition or a plain chain of `&&` terms.
    const rest = head[2];
    assert.ok(
      rest === '' || /^ && \(.*\)$/.test(rest) || !rest.includes('||'),
      `${job.name} gate lets an \`||\` bypass the closed check: ${condition}`,
    );
  }
});
