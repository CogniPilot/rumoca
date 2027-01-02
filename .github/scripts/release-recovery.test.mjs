import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync, mkdirSync, mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';

const workflow = readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');
const releases = {
  'v0.10.3': ['d01ad41f0a01e8fe529f4f78358c5c2947d52f0d', '44e7f5a097b4215b03c6213b1014db8d3dc53028'],
  'v0.12.0': ['ac883e750e30b4c3c7f3f979d2e83aa6b59ada05', '67cbe34bf31dc4ef0e351d268cb3f5491bb7195e'],
};
const [source, tree] = releases['v0.12.0'];

function runDetection({ event = 'workflow_dispatch', ref = 'refs/heads/main', input = 'v0.12.0',
  tagSha = source, actualTree = tree } = {}) {
  const github = { event_name: event, ref, sha: event === 'push' ? source : 'a'.repeat(40) };
  const inputs = { recovery_release: input };
  const envValue = name => {
    const expression = workflow.split('  ' + name + ': ${{ ')[1].split(' }}')[0];
    return new Function('github', 'inputs', 'return ' + expression)(github, inputs);
  };
  const dir = mkdtempSync(join(tmpdir(), 'release-recovery-'));
  try {
    writeFileSync(join(dir, 'git'), `#!/bin/sh
case "$*" in
  "rev-parse refs/tags/$TEST_TAG^{commit}") echo "$TAG_SHA" ;;
  "rev-parse HEAD^{tree}") echo "$ACTUAL_TREE" ;;
  "tag --points-at "*) echo "$TEST_TAG" ;;
  *) exit 19 ;;
esac
`, { mode: 0o755 });
    const block = workflow.split('      - name: Detect v* tag for current commit\n')[1].split('      - name: Retain release')[0];
    const script = block.split('        run: |\n')[1].replace(/^          /gm, '');
    const result = spawnSync('bash', ['-e', '-c', script], {
      encoding: 'utf8', env: { ...process.env, PATH: `${dir}:${process.env.PATH}`, CI_SOURCE_SHA: envValue('CI_SOURCE_SHA'),
        GITHUB_EVENT_NAME: event, GITHUB_REF: ref, CI_RECOVERY_TAG: envValue('CI_RECOVERY_TAG'),
        TEST_TAG: input || 'v0.12.0',
        CI_WORKFLOW_SHA: 'a'.repeat(40), TAG_SHA: tagSha, ACTUAL_TREE: actualTree,
        GITHUB_OUTPUT: join(dir, 'output'), RUNNER_TEMP: dir },
    });
    return { ...result, provenance: result.status === 0 ? readFileSync(join(dir, 'release-provenance.txt'), 'utf8') : null };
  } finally { rmSync(dir, { recursive: true, force: true }); }
}
for (const [input, [tagSha, actualTree]] of Object.entries(releases)) {
  test(`recovery binds ${input} to its own source and the current workflow`, () => {
    const result = runDetection({ input, tagSha, actualTree });
    assert.equal(result.status, 0, result.stderr);
    assert.equal(result.provenance, [
      'source=' + tagSha, 'workflow=' + 'a'.repeat(40), 'tag=' + input, 'tree=' + actualTree, '',
    ].join('\n'));
  });
}
for (const [name, options] of [
  ['moved tag', { tagSha: 'b'.repeat(40) }],
  ['changed source tree', { actualTree: 'b'.repeat(40) }],
  ['different recovery release', { input: 'v0.12.1' }],
  ['dispatch from another branch', { ref: 'refs/heads/other' }],
]) test(`${name} refuses recovery`, () => assert.notEqual(runDetection(options).status, 0));
test('ordinary tag detection still records its content identity', () => {
  assert.equal(runDetection({ event: 'push', ref: 'refs/tags/v0.12.0', input: '' }).status, 0);
});
test('all own-source checkouts bind and verify the content SHA; external corpus stays pinned', () => {
  const steps = workflow.split(/(?=^      - )/m).filter(x => x.includes('uses: actions/checkout@v5'));
  let own = 0, helpers = 0, external = 0;
  for (const step of steps) {
    if (step.includes('repository: CogniPilot/modelica_models')) { assert.match(step, /ref: a41f7c0/); external++; }
    else if (step.includes('path: .release-workflow')) { assert.match(step, /ref: \$\{\{ env.CI_WORKFLOW_SHA \}\}/); helpers++; }
    else { assert.match(step, /ref: \$\{\{ env.CI_SOURCE_SHA \}\}/); own++; }
  }
  // 35 own-source checkouts: the 24 before, plus the Modelica library checks, the Buildings gate, the
  // asset site's deployment, the post-deploy /sim smoke, the MSL tested-main lookup, the four
  // parts Build WASM runs in parallel (npm packages, guide examples, library and /sim, library timing),
  // the WASM browser part of the full-MSL editor gate and the linear algebra benchmark.
  assert.equal(own, 35); assert.equal(helpers, 3); assert.equal(external, 1);
  assert.equal((workflow.match(/name: Verify source checkout identity/g) || []).length, own);
  assert.equal((workflow.match(/test "\$\(git rev-parse HEAD\)" = "\$CI_SOURCE_SHA"/g) || []).length, own);
});
test('publish keeps all required gates and uses content SHA for tag-on-main verification', () => {
  const deploy = workflow.split('\n  deploy:\n')[1];
  for (const gate of ['build-rust-binaries', 'build-python-wheels', 'build-python-sdist', 'coverage-gate', 'msl-merge', 'template-runtime-tests', 'musl-setup-smoke']) assert.ok(deploy.includes(gate));
  assert.match(deploy, /git tag --points-at "\$\{\{ env.CI_SOURCE_SHA \}\}"/);
  assert.match(deploy, /git merge-base --is-ancestor "\$\{\{ env.CI_SOURCE_SHA \}\}" origin\/main/);
  assert.ok(!deploy.includes('${{ github.sha }}'));
});

test('the executed checkout guard refuses a main checkout under the tagged content identity', () => {
  const dir = mkdtempSync(join(tmpdir(), 'release-head-'));
  try {
    writeFileSync(join(dir, 'git'), '#!/bin/sh\nprintf \'%s\\n\' "$ACTUAL_HEAD"\n', { mode: 0o755 });
    const guard = workflow.split('      - name: Verify source checkout identity\n')[1].split('      - ')[0].split('        run: |\n')[1].replace(/^          /gm, '');
    for (const [actual, expected] of [[source, 0], ['a'.repeat(40), 1]]) {
      const result = spawnSync('bash', ['-e', '-c', guard], { env: { ...process.env, PATH: `${dir}:${process.env.PATH}`, ACTUAL_HEAD: actual, CI_SOURCE_SHA: source, CI_WORKFLOW_SHA: 'b'.repeat(40) } });
      assert.equal(result.status, expected);
    }
  } finally { rmSync(dir, { recursive: true, force: true }); }
});

test('deploy requires all direct gates even when the PR-only baseline was skipped', () => {
  const deploy = workflow.split('\n  deploy:\n')[1];
  const gates = deploy.match(/\n    needs: \[([^\]]+)\]/)[1].split(', ');
  const predicate = deploy.match(/\n    if: >-\n((?:      .+\n)+)/)[1]
    .replace(/needs\.([\w-]+)/g, "needs['$1']");
  const evaluate = new Function('github', 'needs', 'startsWith', 'cancelled', 'failure',
    'return (' + predicate + ')');
  const needs = Object.fromEntries(gates.map(id => [id, { result: 'success' }]));
  needs['detect-release-tag'].outputs = { is_release: 'true' };
  const push = { event_name: 'push', ref: 'refs/tags/v0.12.0', event: {} };
  const recovery = { ...push, event_name: 'workflow_dispatch', ref: 'refs/heads/main' };
  const allowed = (github, cancel = false, failed = false) => evaluate(
    github, needs, (value, prefix) => value.startsWith(prefix), () => cancel, () => failed,
  );
  for (const event of [push, recovery]) {
    assert.equal(allowed(event), true);
    assert.equal(allowed(event, true), false);
    assert.equal(allowed(event, false, true), false);
    for (const gate of gates) {
      for (const result of ['skipped', 'failure', 'cancelled']) {
        needs[gate].result = result;
        assert.equal(allowed(event), false, gate + ' was ' + result);
      }
      needs[gate].result = 'success';
    }
  }
  assert.equal(allowed({ ...push, event: { action: 'closed' } }), false);
  assert.equal(allowed({ ...push, ref: 'refs/heads/main' }), false);
  assert.equal(allowed({ ...push, event_name: 'pull_request' }), false);
  assert.equal(allowed({ ...recovery, ref: 'refs/heads/fix' }), false);
  needs['detect-release-tag'].outputs.is_release = 'false';
  assert.equal(allowed(push), false);
  assert.equal(allowed(recovery), false);
});

test('Pages stages the tested dashboard from the selected revision without changing the release sources', () => {
  const stage = workflow.split('      - name: Stage the Buildings report alongside the guides\n')[1].split('\n      - name:')[0];
  const script = stage.split('        run: |\n')[1].replace(/^          /gm, '');
  const dir = mkdtempSync(join(tmpdir(), 'recovery-pages-'));
  const sha = 'a'.repeat(40);
  try {
    // The tagged tree predates the dashboard. Only the workflow checkout has it.
    const root = join(dir, '.release-workflow');
    mkdirSync(join(root, 'packages/library-report'), { recursive: true });
    mkdirSync(join(root, 'assets/brand'), { recursive: true });
    for (const file of ['index.html', 'report.js', 'report.css', 'report.test.cjs']) {
      writeFileSync(join(root, 'packages/library-report', file), file);
    }
    writeFileSync(join(root, 'assets/brand/rumoca.svg'), 'brand');
    writeFileSync(join(dir, 'git'), `#!/usr/bin/env bash
[[ "$*" == "-C .release-workflow rev-parse HEAD" ]] && echo ${sha}
`, { mode: 0o755 });
    writeFileSync(join(dir, 'node'), '#!/usr/bin/env bash\n[[ "$1" == --test && -f "$2" ]]\n', { mode: 0o755 });
    writeFileSync(join(dir, 'curl'), '#!/usr/bin/env bash\nexit 22\n', { mode: 0o755 });
    const run = (event, workflowSha) => spawnSync('bash', ['-c', script], {
      cwd: dir, encoding: 'utf8',
      env: { ...process.env, PATH: `${dir}:${process.env.PATH}`, RUNNER_TEMP: dir,
        GITHUB_EVENT_NAME: event, CI_WORKFLOW_SHA: workflowSha },
    });
    // A regular build cannot take the recovery copy or quietly omit a missing dashboard.
    assert.notEqual(run('push', sha).status, 0);
    assert.notEqual(run('workflow_dispatch', 'b'.repeat(40)).status, 0);
    const result = run('workflow_dispatch', sha);
    assert.equal(result.status, 0, result.stderr);
    for (const file of ['index.html', 'report.js', 'report.css', 'rumoca.svg']) {
      assert.equal(readFileSync(join(dir, 'gh-pages/library-report', file), 'utf8'), file === 'rumoca.svg' ? 'brand' : file);
    }
  } finally { rmSync(dir, { recursive: true, force: true }); }
});

const deploySteps = workflow.split('\n  deploy:\n')[1].split('      - name: ').slice(1);

test('the library and Standard Pack ship on both tag pushes and v0.12.0 recovery', () => {
  const exporter = deploySteps.find(step => step.startsWith('Prepare the Standard Pack glTF exporter\n'));
  const pack = deploySteps.find(step => step.includes('package-library.mjs'));
  assert.match(pack, /package-library\.mjs "\$\{tag#v\}" release-assets\n/);
  assert.match(pack, /package-library\.mjs "\$\{tag#v\}" release-assets --standard\n/);
  for (const step of [exporter, pack]) {
    const allowed = new Function('steps', 'return ' + step.match(/^        if: (.+)$/m)[1]);
    for (const [name, expected] of [['v0.10.3', false], ['v0.12.0', true], ['v0.12.1', true]]) {
      assert.equal(allowed({ tag: { outputs: { name } } }), expected);
    }
  }
});

test('registry publishes depend on their own setup after the bundle and stop on cancellation', () => {
  const stages = deploySteps.slice(deploySteps.findIndex(step => step.startsWith('Stage Python packages')));
  function enabled(failed, cancelled = false) {
    const steps = { bundle: { outcome: failed === 'bundle' ? 'failure' : 'success' } };
    const ran = [];
    for (const step of stages) {
      const predicate = step.match(/^        if: \$\{\{ (.+) \}\}$/m)[1];
      const ok = new Function('steps', 'cancelled', 'return ' + predicate)(steps, () => cancelled);
      const id = step.match(/^        id: (\w+)$/m)?.[1];
      if (id) steps[id] = { outcome: !ok ? 'skipped' : id === failed ? 'failure' : 'success' };
      if (ok && !id) ran.push(step.split('\n')[0]);
    }
    return ran;
  }
  const python = 'Publish Python packages to PyPI';
  const npm = 'Publish npm package to npmjs';
  assert.deepEqual(enabled('bundle'), []);
  assert.deepEqual(enabled(null, true), []);
  assert.deepEqual(enabled(null), [python, npm]);
  assert.deepEqual(enabled('python_dist'), [npm]);
  assert.deepEqual(enabled('npm_setup'), [python]);
});

test('musl packaging keeps static linking without modifying the tagged Cargo config', () => {
  const step = workflow.split('      - name: Configure musl build (Linux musl)\n')[1].split('      - name: ')[0];
  const script = step.split('        run: |\n')[1].replace(/^          /gm, '');
  for (const target of ['x86_64-unknown-linux-musl', 'aarch64-unknown-linux-musl']) {
    const dir = mkdtempSync(join(tmpdir(), 'release-musl-'));
    try {
      mkdirSync(join(dir, '.cargo'));
      const config = join(dir, '.cargo/config.toml');
      writeFileSync(config, '[build]\ntarget-dir="target"\n');
      mkdirSync(join(dir, 'fixed-packaging'));
      writeFileSync(join(dir, 'fixed-packaging/prepare-musl-libudev.sh'), 'exit 0\n');
      const envFile = join(dir, 'environment');
      const result = spawnSync('bash', ['-e', '-c', script.replaceAll('${{ matrix.target }}', target)], {
        cwd: dir, encoding: 'utf8', env: { ...process.env, GITHUB_ENV: envFile, RUNNER_TEMP: dir },
      });
      assert.equal(result.status, 0, result.stderr);
      assert.equal(readFileSync(config, 'utf8'), '[build]\ntarget-dir="target"\n');
      const suffix = target.replaceAll('-', '_');
      const key = 'CARGO_TARGET_' + suffix.toUpperCase();
      const env = readFileSync(envFile, 'utf8').split('\n');
      assert.ok(env.includes('CC_' + suffix + '=musl-gcc'));
      assert.ok(env.includes(key + '_LINKER=musl-gcc'));
      assert.ok(env.includes(key + '_RUSTFLAGS=-C link-arg=-static'));
    } finally { rmSync(dir, { recursive: true, force: true }); }
  }
});
