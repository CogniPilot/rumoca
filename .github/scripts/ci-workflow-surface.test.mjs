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

test('the workflow inventory includes the scheduled, read-only generator comparison', () => {
  // Helpers fired after CI or on branch deletion add an Actions entry per run;
  // their work now happens inside CI. A fork PR's MSL summary goes to its own
  // job summary, so no workflow_run publisher with a write token is needed.
  const names = readdirSync(workflows).filter(name => /\.ya?ml$/.test(name)).sort();
  assert.deepEqual(names, [
    'agibot-native-speed.yml',
    'ci.yml',
    'generator-comparison.yml',
    'microduck-benchmark.yml',
    'microduck-native-speed.yml',
    'nightly.yml',
  ]);
  const comparison = readFileSync(new URL('generator-comparison.yml', workflows), 'utf8');
  const triggers = comparison.match(/^on:\n((?:[ \t].*\n|\n)+)/m)?.[1];
  assert.deepEqual(triggers?.match(/^  \S.*$/gm), ['  schedule:', '  workflow_dispatch:']);
  assert.match(comparison, /^permissions:\n  contents: read\n+jobs:/m);
  assert.doesNotMatch(comparison, /^ +permissions:/m);
});

test('the MicroDuck benchmark runs on demand or against a pinned winner for main', () => {
  const agibot = readFileSync(new URL('agibot-native-speed.yml', workflows), 'utf8');
  assert.deepEqual(jobs(agibot).map(job => job.name), ['benchmark']);
  assert.match(agibot, /pull_request:\n    branches: \[main\]/);
  assert.match(agibot, /github\.event\.pull_request\.head\.repo\.full_name == github\.repository/);
  const native = readFileSync(new URL('microduck-native-speed.yml', workflows), 'utf8');
  assert.deepEqual(jobs(native).map(job => job.name), ['cpu', 'gpu']);
  assert.match(native, /pull_request:\n    branches: \[main\]/);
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
  assert.match(ci, /^  cancel-in-progress: \$\{\{ github\.event_name != 'push' \}\}$/m);
});

test('a fork PR concurrency group uses its PR number', () => {
  const group = ci.match(/^  group: (.*)$/m)?.[1];
  assert.ok(group, 'the workflow has a concurrency group');
  // A PR is named by its number, so a fork branch called `main` gets `pr-<n>`.
  assert.ok(!group.includes('head_ref'), group);
  assert.ok(group.includes("github.event_name == 'pull_request' && format('pr-{0}', github.event.pull_request.number)"), group);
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

test('the compile cache installs one pinned sccache, the version its write-error kinds were checked against', () => {
  // sccache names its GHA cache after its own version (src/cache/gha.rs), so
  // an unpinned upgrade starts every leg cold. The statistics step's labels
  // follow that version's write-error line; a bump re-checks them.
  const action = readFileSync(new URL('../actions/rust-compile-cache/action.yml', import.meta.url), 'utf8');
  const install = action.match(/uses: mozilla-actions\/sccache-action@\S+\n      with:\n(?:        .*\n)*?        version: (\S+)\n/);
  assert.ok(install, 'the sccache-action step names a version');
  assert.equal(install[1], 'v0.23.0');
  const actions = new URL('../actions/', import.meta.url);
  const files = [
    ...readdirSync(workflows).filter(name => /\.ya?ml$/.test(name)).map(name => new URL(name, workflows)),
    ...readdirSync(actions).map(name => new URL(`${name}/action.yml`, actions)),
  ];
  const installs = files.flatMap(file => readFileSync(file, 'utf8').match(/sccache-action@|cargo install[^\n]*sccache|cargo binstall[^\n]*sccache/g) ?? []);
  assert.deepEqual(installs, ['sccache-action@'], 'sccache is installed only by the compile cache action');
});

test('only the five pinned legs write the compile cache', () => {
  // GitHub accepts 200 cache uploads a minute per repository, and sccache
  // uploads each compiled object once without retrying a refused one, and
  // the writers' objects must fit the 10 GB cache. So the writers are pinned
  // here: a new job that uses the action only reads.
  const action = readFileSync(new URL('../actions/rust-compile-cache/action.yml', import.meta.url), 'utf8');
  assert.match(action, /\n  writes:\n(?:      .*\n|    description: >-\n)*    required: false\n    default: 'false'\n/);
  assert.match(action, /SCCACHE_GHA_RW_MODE: \$\{\{ inputs\.writes == 'true' && github\.event_name == 'push' && github\.ref == 'refs\/heads\/main' && 'READ_WRITE' \|\| 'READ_ONLY' \}\}/);
  const uses = jobs(ci).flatMap(job =>
    [...job.text.matchAll(/uses: \.\/\.github\/actions\/rust-compile-cache\n((?:        .*\n)*)/g)]
      .map(step => [job.name, step[1].match(/^          writes: (.*)$/m)?.[1] ?? 'false']));
  assert.deepEqual(uses, [
    // Test (ubuntu, macOS, Windows) and Test (Windows, clippy and binaries).
    ['test', "${{ matrix.part == 'test' || (matrix.part == 'lint' && matrix.os == 'windows-2025') }}"],
    ['template-runtime-tests', 'false'],
    ['coverage-gate', 'true'],
  ]);
  for (const name of readdirSync(workflows).filter(name => name !== 'ci.yml')) {
    assert.doesNotMatch(readFileSync(new URL(name, workflows), 'utf8'), /rust-compile-cache/, name);
  }
});
