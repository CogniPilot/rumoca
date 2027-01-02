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
  tagSha = source, actualTree = tree, workflowSha = 'a'.repeat(40) } = {}) {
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
        CI_WORKFLOW_SHA: workflowSha, GITHUB_SHA: github.sha, TAG_SHA: tagSha, ACTUAL_TREE: actualTree,
        GITHUB_OUTPUT: join(dir, 'output'), RUNNER_TEMP: dir },
    });
    return { ...result, outputText: result.status === 0 ? readFileSync(join(dir, 'output'), 'utf8') : null,
      provenance: result.status === 0 ? readFileSync(join(dir, 'release-provenance.txt'), 'utf8') : null };
  } finally { rmSync(dir, { recursive: true, force: true }); }
}
for (const [input, [tagSha, actualTree]] of Object.entries(releases)) {
  test(`recovery binds ${input} to its own source and the current workflow`, () => {
    const result = runDetection({ input, tagSha, actualTree });
    assert.equal(result.status, 0, result.stderr);
    assert.equal(result.outputText, 'is_release=true\ntag=' + input + '\n');
    assert.equal(result.provenance, [
      'source=' + tagSha, 'workflow=' + 'a'.repeat(40), 'tag=' + input, 'tree=' + actualTree, '',
    ].join('\n'));
  });
}
for (const [name, options] of [
  ['wrong main workflow', { workflowSha: 'c'.repeat(40) }],
  ['moved tag', { tagSha: 'b'.repeat(40) }],
  ['changed source tree', { actualTree: 'b'.repeat(40) }],
  ['different recovery release', { input: 'v0.12.1' }],
  ['unlisted legacy release', { input: 'v0.10.4' }],
  ['legacy tag with newer tree', { input: 'v0.10.3', tagSha: releases['v0.10.3'][0] }],
  ['legacy tree with newer tag', { input: 'v0.10.3', actualTree: releases['v0.10.3'][1] }],
  ['dispatch from another branch', { ref: 'refs/heads/other' }],
]) test(`${name} refuses recovery`, () => assert.notEqual(runDetection(options).status, 0));
test('ordinary tag detection still records its content identity', () => {
  const push = { event: 'push', ref: 'refs/tags/v0.12.0', input: '' };
  const result = runDetection(push);
  assert.equal(result.status, 0, result.stderr);
  assert.equal(result.outputText, 'is_release=true\ntag=v0.12.0\n');
  assert.notEqual(runDetection({ ...push, tagSha: 'b'.repeat(40) }).status, 0);
});
test('all own-source checkouts bind and verify the content SHA; external corpus stays pinned', () => {
  const steps = workflow.split(/(?=^      - )/m).filter(x => x.includes('uses: actions/checkout@v5'));
  let own = 0, helpers = 0, external = 0;
  for (const step of steps) {
    if (step.includes('repository: CogniPilot/modelica_models')) { assert.match(step, /ref: a41f7c0/); external++; }
    else if (step.includes('path: .release-workflow')) { assert.match(step, /ref: \$\{\{ env.CI_WORKFLOW_SHA \}\}/); helpers++; }
    else { assert.match(step, /ref: \$\{\{ env.CI_SOURCE_SHA \}\}/); own++; }
  }
  // 36 own-source checkouts: the qualifier, the 24 before, the Modelica library checks, the Buildings gate, the
  // asset site's deployment, the post-deploy /sim smoke, the MSL tested-main lookup, the four
  // parts Build WASM runs in parallel (npm packages, guide examples, library and /sim, library timing),
  // the WASM browser part of the full-MSL editor gate and the linear algebra benchmark.
  assert.equal(own, 36); assert.equal(helpers, 3); assert.equal(external, 1);
  assert.equal((workflow.match(/name: Verify source checkout identity/g) || []).length, own);
  assert.equal((workflow.match(/test "\$\(git rev-parse HEAD\)" = "\$CI_SOURCE_SHA"/g) || []).length, own);
});
test('release publication is downstream of one complete qualification', () => {
  const jobs = new Map([...workflow.matchAll(/^  ([a-z][a-z0-9-]*):\s*\n([\s\S]*?)(?=^  [a-z][a-z0-9-]*:\s*\n|(?![\s\S]))/gm)]
    .map(([, name, body]) => [name, body]));
  const needs = name => /(?:^|\n)    needs: \[([^\]]+)\]/.exec(jobs.get(name))?.[1].split(', ').map(x => x.trim()) ?? [];
  const ancestors = (name, seen = new Set()) => {
    for (const dep of needs(name)) {
      assert.notEqual(dep, name);
      if (!seen.has(dep)) { seen.add(dep); ancestors(dep, seen); }
    }
    return seen;
  };
  const gates = ['fmt', 'lint', 'test', 'build-rust-binaries', 'build-python-wheels', 'build-python-sdist',
    'coverage-gate', 'kani', 'nix-checks', 'msl-merge', 'template-runtime-tests', 'musl-setup-smoke',
    'modelica-library', 'buildings-gate', 'modelicatest-gate', 'modelica-models-gate'];
  for (const publisher of ['deploy-pages', 'deploy-cloudflare', 'deploy']) {
    const ancestry = ancestors(publisher);
    assert.ok(ancestry.has('qualify-release'), publisher);
    for (const gate of gates) assert.ok(ancestry.has(gate), `${publisher} must wait for ${gate}`);
    assert.match(jobs.get(publisher), /needs.qualify-release.result == 'success'/);
  }
  const qualify = jobs.get('qualify-release');
  assert.match(qualify, /git rev-parse "refs\/tags\/\$tag\^\{commit\}"/);
  assert.match(qualify, /git merge-base --is-ancestor "\$CI_SOURCE_SHA" origin\/main/);
  assert.ok(ancestors('deploy').has('deploy-cloudflare'));
  assert.match(qualify, /Stage qualified release bundle/);
  assert.match(qualify, /sha256sum \* > SHA256SUMS/);
  assert.match(jobs.get('deploy'), /sha256sum --check SHA256SUMS/);
  assert.doesNotMatch(jobs.get('deploy'), /--clobber/);
  assert.ok(!jobs.get('deploy').includes('${{ github.sha }}'));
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

test('new releases always seal and verify the current tag, historical recovery has a separate digest', () => {
  for (const [job, mode] of [['qualify-release', 'seal'], ['deploy', 'verify']]) {
    const body = workflow.split(`\n  ${job}:\n`)[1].split(/^  [a-z][a-z0-9-]*:\n/m)[0];
    const steps = body.split('      - name: ');
    const exact = steps.filter(step => step.includes('release_qualification.py ' + mode));
    assert.equal(exact.length, 1);
    assert.match(exact[0], /if: github.event_name == 'push'\n/);
    const historical = steps.filter(step => /run: [*&]recovery_digest/.test(step));
    assert.equal(historical.length, 1);
    assert.match(historical[0], /if: github.event_name == 'workflow_dispatch'\n/);
  }
});

test('the executed qualifier accepts only a complete exact current-source and run bundle', () => {
  const result = spawnSync('python3', [new URL('release_qualification_test.py', import.meta.url).pathname],
    { encoding: 'utf8' });
  assert.equal(result.status, 0, result.stdout + result.stderr);
});

// Execute the folded predicates, including the status functions that override
// GitHub's implicit success() when the PR-only ancestor was skipped.
function releaseGate(name) {
  const job = workflow.split('\n  ' + name + ':\n')[1].split(/^  [a-z][a-z0-9-]*:\n/m)[0];
  const gates = job.match(/\n    needs: \[([^\]]+)\]/)[1].split(', ');
  const predicate = job.match(/\n    if: >-\n((?:      .+\n)+)/)[1]
    .replace(/needs\.([\w-]+)/g, "needs['$1']");
  assert.match(predicate, /!cancelled\(\)/);
  assert.match(predicate, /!failure\(\)/);
  const evaluate = new Function('github', 'needs', 'startsWith', 'cancelled', 'failure', 'always',
    'return (' + predicate + ')');
  const needs = Object.fromEntries(gates.map(id => [id, { result: 'success' }]));
  needs['detect-release-tag'].outputs = { is_release: 'true', tag: push.ref_name };
  if (needs['qualify-release']) needs['qualify-release'].outputs = { receipt_sha256: '1'.repeat(64), recovery_sha256: '' };
  const allowed = (github, cancel = false, failed = false) => evaluate(
    github, needs, (value, prefix) => value.startsWith(prefix), () => cancel, () => failed, () => true,
  );
  return { gates, needs, allowed };
}

const push = { event_name: 'push', ref: 'refs/tags/v1.0.0', ref_name: 'v1.0.0', event: {} };
const recovery = { event_name: 'workflow_dispatch', ref: 'refs/heads/main', ref_name: 'main', event: { inputs: {} } };

test('the exact qualification waits for all upstream checks and A3 coverage', () => {
  const { gates } = releaseGate('qualify-release');
  assert.deepEqual(gates.sort(), [
    'detect-release-tag', 'musl-setup-smoke', 'fmt', 'lint', 'test', 'coverage-gate', 'kani',
    'nix-checks', 'msl-merge', 'modelicatest-gate', 'modelica-models-gate', 'modelica-library',
    'buildings-gate', 'editor-msl-smoke', 'editor-wasm-browser-smoke', 'template-runtime-tests',
    'docs', 'vscode', 'playground', 'build-wasm', 'build-rust-binaries', 'build-python-wheels',
    'build-python-sdist',
  ].sort());
});

for (const job of ['qualify-release', 'deploy-pages', 'deploy-cloudflare', 'deploy']) {
  test(job + ' requires every direct success even with the PR-only ancestor skipped', () => {
    const { gates, needs, allowed } = releaseGate(job);
    assert.equal(allowed(push), true);
    assert.equal(allowed(push, true), false);
    assert.equal(allowed(push, false, true), false);
    assert.equal(allowed({ ...recovery, event: { inputs: { recovery_release: push.ref_name } } }), false);
    needs['detect-release-tag'].outputs.tag = 'v1.0.1';
    assert.equal(allowed(push), false);
    needs['detect-release-tag'].outputs.tag = push.ref_name;
    if (needs['qualify-release']) {
      needs['qualify-release'].outputs = { receipt_sha256: '', recovery_sha256: '2'.repeat(64) };
      assert.equal(allowed(push), false, 'historical digest cannot authorize a new release');
      needs['qualify-release'].outputs = { receipt_sha256: '1'.repeat(64), recovery_sha256: '' };
    }
    for (const gate of gates) {
      for (const result of ['skipped', 'failure', 'cancelled', '']) {
        needs[gate].result = result;
        assert.equal(allowed(push), false, gate + ' was ' + result);
        assert.equal(allowed(recovery), false, gate + ' was ' + result);
      }
      needs[gate].result = 'success';
    }
    assert.equal(allowed({ ...push, event: { action: 'closed' } }), false);
    assert.equal(allowed({ ...push, ref: 'refs/heads/main' }), false);
    assert.equal(allowed({ ...push, event_name: 'pull_request' }), false);
    assert.equal(allowed({ ...recovery, ref: 'refs/heads/fix' }), false);
    needs['detect-release-tag'].outputs.is_release = 'false';
    assert.equal(allowed(push), false);
    assert.equal(allowed(recovery), false);
  });
}

for (const tag of Object.keys(releases)) {
  const dispatch = { ...recovery, event: { inputs: { recovery_release: tag } } };
  for (const job of ['qualify-release', 'deploy-pages', 'deploy-cloudflare', 'deploy']) {
    test(job + ' enforces the historical route for ' + tag, () => {
      const { gates, needs, allowed } = releaseGate(job);
      const detection = needs['detect-release-tag'].outputs;
      detection.tag = tag;
      const seal = needs['qualify-release'];
      if (seal) seal.outputs = { receipt_sha256: '', recovery_sha256: '2'.repeat(64) };
      if (job === 'deploy') needs['deploy-cloudflare'].result = 'skipped';
      assert.equal(allowed(dispatch), job !== 'deploy-cloudflare');
      assert.equal(allowed(dispatch, true), false);
      assert.equal(allowed(dispatch, false, true), false);
      assert.equal(allowed({ ...dispatch, ref: 'refs/heads/other' }), false);
      assert.equal(allowed(recovery), false);
      detection.is_release = 'false';
      assert.equal(allowed(dispatch), false);
      detection.is_release = 'true';
      for (const gate of gates) {
        const expected = needs[gate].result;
        for (const result of ['success', 'skipped', 'failure', 'cancelled', '']) {
          if (result === expected) continue;
          needs[gate].result = result;
          assert.equal(allowed(dispatch), false, gate + ' was ' + result);
        }
        needs[gate].result = expected;
      }
      detection.tag = Object.keys(releases).find(other => other !== tag);
      assert.equal(allowed(dispatch), false);
      detection.tag = push.ref_name;
      assert.equal(allowed({ ...recovery, event: { inputs: { recovery_release: push.ref_name } } }), false);
      detection.tag = tag;
      if (seal) {
        seal.outputs = { receipt_sha256: '1'.repeat(64), recovery_sha256: '' };
        assert.equal(allowed(dispatch), false);
      }
    });
  }
}

test('only an untagged main push retains its independent site preview', () => {
  const main = { ...push, ref: 'refs/heads/main' };
  for (const job of ['deploy-pages', 'deploy-cloudflare']) {
    const { needs, allowed } = releaseGate(job);
    needs['qualify-release'].result = 'skipped';
    assert.equal(allowed(main), false);
    needs['detect-release-tag'].outputs.is_release = 'false';
    assert.equal(allowed(main), true);
    assert.equal(allowed(push), false);
    assert.equal(allowed(recovery), false);
    needs['qualify-release'].result = 'failure';
    assert.equal(allowed(main), false);
  }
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

const stepsForJob = name => workflow.split('\n  ' + name + ':\n')[1].split(/^  [a-z][a-z0-9-]*:\n/m)[0].split('      - name: ').slice(1);
const deploySteps = stepsForJob('deploy');
const qualifySteps = stepsForJob('qualify-release');

test('the library and Standard Pack ship on both tag pushes and v0.12.0 recovery', () => {
  const exporter = qualifySteps.find(step => step.startsWith('Prepare the Standard Pack glTF exporter\n'));
  const pack = qualifySteps.find(step => step.includes('package-library.mjs'));
  assert.ok(qualifySteps.indexOf(pack) < qualifySteps.findIndex(step => step.startsWith('Stage qualified release bundle')));
  assert.ok(!deploySteps.some(step => step.includes('package-library.mjs')));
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
  const upload = deploySteps.findIndex(step => step.startsWith('Upload release assets'));
  const verify = deploySteps.findIndex(step => step.startsWith('Verify qualified bundle identity'));
  const exact = deploySteps.findIndex(step => step.startsWith('Verify exact tag qualification'));
  const recovery = deploySteps.findIndex(step => step.startsWith('Verify pinned recovery assets'));
  const marketplace = deploySteps.findIndex(step => step.startsWith('Set up marketplace publication tools'));
  assert.ok(verify > 0 && exact > verify && recovery > exact && upload > recovery && marketplace > upload);
  assert.match(deploySteps[upload], /^        id: bundle$/m);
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

test('recovery uses only the embedded checks available in each tagged tree', () => {
  const names = [
    'Install the pinned ARM cross toolchain (Linux)',
    'Embedded comparison pin (Linux)',
    'Check both generated GALEC C targets (C99 preflight only)',
    'Pin Python for eFMI replay',
    'Check out the eFMI compatibility checker',
    'Replay assurance controls and eFMI compatibility',
    'Verify scheduled numerical kernels (Linux)',
  ];
  const steps = names.map(name => {
    const body = workflow.split('      - name: ' + name + '\n')[1].split('      - name: ')[0];
    const condition = body.match(/^        if: (.+)$/m)[1];
    const enabled = new Function('matrix', 'env', 'github', 'return ' + condition);
    return { body, enabled };
  });
  const commands = (tag, event) => steps
    .filter(step => step.enabled({ part: 'binaries' }, { CI_RECOVERY_TAG: tag }, { event_name: event }))
    .map(step => step.body).join('\n');
  assert.equal(commands('v0.10.3', 'workflow_dispatch'), '');
  const recovery = commands('v0.12.0', 'workflow_dispatch');
  assert.match(recovery, /sha256sum --check --strict/);
  assert.match(recovery, /cargo xtask verify embedded /);
  assert.doesNotMatch(recovery, /install-embedded-arm\.sh|verify (misra|generated-c|generator-comparison)|check_efmi_beta2|test_misra_assessment|python3 -m unittest/);
  const current = commands('', 'pull_request');
  assert.match(current, /verify generated-c/);
  assert.match(current, /test_misra_assessment/);
  assert.match(current, /check_efmi_beta2/);
  assert.doesNotMatch(current, /verify misra/);
  assert.match(current, /verify generator-comparison --smoke --battery voltage/);
});
