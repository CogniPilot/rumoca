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

test('the MicroDuck benchmark runs on demand or against a pinned winner for main', () => {
  // Helpers fired after CI or on branch deletion add an Actions entry per run;
  // their work now happens inside CI. A fork PR's MSL summary goes to its own
  // job summary, so no workflow_run publisher with a write token is needed.
  const names = readdirSync(workflows).filter(name => /\.ya?ml$/.test(name)).sort();
  assert.deepEqual(names, ['ci.yml', 'microduck-benchmark.yml', 'nightly.yml']);
  const benchmark = readFileSync(new URL('microduck-benchmark.yml', workflows), 'utf8');
  const triggers = benchmark.match(/^on:\n((?:[ \t].*\n|\n)+)/m)?.[1];
  assert.deepEqual(triggers?.match(/^  \S.*$/gm), ['  pull_request:', '  push:', '  workflow_dispatch:']);
  for (const event of ['pull_request', 'push']) {
    assert.ok(triggers.includes(`  ${event}:\n    branches: [main]\n`));
  }
  const compare = jobs(benchmark);
  assert.deepEqual(compare.map(job => job.name), ['compare']);
  assert.match(compare[0].text, /^    if: github\.event_name == 'workflow_dispatch' \|\| vars\.MICRODUCK_SPEED_BASELINE_SHA != ''$/m);
  assert.match(compare[0].text, /BENCHMARK_SUITE: \$\{\{ inputs\.suite \|\| 'boardwalk-faster' \}\}/);
});

test('a fork PR writes its MSL summary to the job summary, and only a same-repo PR comments', () => {
  const comment = ci.slice(ci.indexOf('      - name: Publish MSL PR summary comment\n'));
  assert.match(comment.slice(0, 400), /head\.repo\.full_name == github\.repository/);
  const fork = ci.slice(ci.indexOf('      - name: Write MSL PR summary to the job summary (fork PRs)\n'));
  assert.ok(fork.startsWith('      - name: Write MSL PR summary'), 'the fork summary step exists');
  const step = fork.slice(0, fork.indexOf('\n      - name:', 10));
  assert.match(step, /head\.repo\.full_name != github\.repository/);
  assert.match(step, /msl_pr_comment\.md/);
  assert.match(step, /\$GITHUB_STEP_SUMMARY/);
});

test('closing a PR triggers CI so its concurrency group cancels the PR runs', () => {
  const trigger = ci.slice(ci.indexOf('  pull_request:\n'), ci.indexOf('  workflow_dispatch:\n'));
  assert.match(trigger, /branches: \['main'\]/);
  assert.match(trigger, /types: \[opened, synchronize, reopened, closed\]/);
  // Main pushes share one group, so a newer main push cancels the older main
  // run; a tag keeps a group per commit and is never cancelled.
  assert.match(ci, /cancel-in-progress: \$\{\{ github\.event_name != 'push' \|\| github\.ref == 'refs\/heads\/main' \}\}/);
});

test('a PR group can never equal the main group, whatever the PR branch is called', () => {
  const group = ci.match(/^  group: (.*)$/m)?.[1];
  assert.ok(group, 'the workflow has a concurrency group');
  // A PR is named by its number, so a fork branch called `main` gets `pr-<n>`.
  assert.ok(!group.includes('head_ref'), group);
  assert.ok(group.includes("github.event_name == 'pull_request' && format('pr-{0}', github.event.pull_request.number)"), group);
  // The only way to the `main` group is a push to refs/heads/main.
  const mainTerms = group.match(/\([^()]*'main'\)/g) ?? [];
  assert.deepEqual(mainTerms, ["(github.event_name == 'push' && github.ref == 'refs/heads/main' && 'main')"]);
  assert.equal(group.split("'main'").length - 1, 1, group);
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
