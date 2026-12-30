import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { test } from 'node:test';
import { spawnSync, execFileSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import { ARTIFACT_NAME, testedMainSha, findMainArtifact, resolveMainArtifact, readFullSnapshot,
  recordMainSnapshot, readMainBaseline, downloadMainArtifact, compareModels, compareAndAnnotate, readReviewedStageDrops,
  STAGE_DROPS_FILE, renderMainComparison, writeBaselineFailure, TESTED_MAIN_WAIT_MS } from './msl-main-baseline.mjs';

const MAIN = '1'.repeat(40), MERGE = '2'.repeat(40), HEAD = '3'.repeat(40);
const repo = { owner: 'owner', repo: 'project' };
const binding = { sha: MAIN, runId: 7, artifactId: 9 };
const marker = '<!-- rumoca-msl-quality-summary -->';

function row(model_name, sim_status = 'sim_ok') {
  return { model_name, phase_reached: 'Success', is_balanced: true,
    initial_balance_ok: true, ir_solve_seconds: 0.1, ic_status: 'ic_ok', sim_status };
}

function snapshot(sha = MAIN, rows = [row('Modelica.A'), row('Modelica.B')]) {
  return { quality: { git_commit: sha, run_scope: 'full', parity_measured: true,
    msl_version: '4.1.0', omc_version: '1.26', quality_gate_version: 14, sim_target_models: 2 },
  results: { git_commit: sha, msl_version: '4.1.0', model_results: rows } };
}

function directory(t, data) {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'msl-main-baseline-test-'));
  t.after(() => fs.rmSync(dir, { recursive: true, force: true }));
  fs.writeFileSync(path.join(dir, 'msl_quality_current.json'), JSON.stringify(data.quality));
  fs.writeFileSync(path.join(dir, 'msl_results.json'), JSON.stringify(data.results));
  return dir;
}

function run(overrides = {}) {
  return { id: 7, head_sha: MAIN, head_branch: 'main', event: 'push', status: 'completed',
    conclusion: 'failure', head_repository: { full_name: 'owner/project' }, ...overrides };
}

function artifact(overrides = {}) {
  return { id: 9, name: ARTIFACT_NAME, expired: false, workflow_run: { head_sha: MAIN }, ...overrides };
}

function api(runs, artifacts) {
  const calls = [];
  return { calls, rest: { actions: { listWorkflowRuns: 'runs', listWorkflowRunArtifacts: 'artifacts' } },
    paginate: async (method, args) => {
      calls.push({ method, args });
      return method === 'runs' ? runs() : artifacts(args.run_id);
    } };
}

test('PR baseline is the test merge first parent, never the branch point or head', () => {
  assert.equal(testedMainSha(MERGE, MERGE + ' ' + MAIN + ' ' + HEAD), MAIN);
  assert.throws(() => testedMainSha(MERGE, HEAD + ' ' + MAIN + ' ' + HEAD), /checkout does not match/);
  assert.throws(() => testedMainSha(MAIN, MAIN + ' ' + HEAD), /test merge/);
  assert.throws(() => testedMainSha(MERGE, MERGE), /first parent/);
});

test('exact push/main artifact is used even when unrelated CI failed', async () => {
  const github = api(() => [run()], () => [artifact()]);
  assert.deepEqual(await findMainArtifact({ github, repo, sha: MAIN }), binding);
  assert.equal(github.calls[0].args.head_sha, MAIN);
  assert.equal(github.calls[0].args.workflow_id, 'ci.yml');
});

test('pending main snapshot waits and accepts its artifact before unrelated jobs finish', async () => {
  let time = 0, attempts = 0;
  const github = api(() => [run({ status: 'in_progress' })], () => ++attempts === 2 ? [artifact()] : []);
  const result = await findMainArtifact({ github, repo, sha: MAIN, now: () => time,
    sleep: async ms => { time += ms; }, pollMs: 5, timeoutMs: 10 });
  assert.deepEqual(result, binding);
  assert.equal(time, 5);
});

test('no different SHA, fork, PR event or branch artifact can substitute for main', async () => {
  for (const overrides of [{ head_sha: HEAD }, { event: 'pull_request' },
    { head_branch: 'feature' }, { head_repository: { full_name: 'fork/project' } }]) {
    const github = api(() => [run(overrides)], () => [artifact()]);
    await assert.rejects(findMainArtifact({ github, repo, sha: MAIN, timeoutMs: 0 }), /baseline pending/);
    assert.equal(github.calls.filter(c => c.method === 'artifacts').length, 0);
  }
});

test('completed missing, expired, pending timeout and API failure stay distinct', async () => {
  await assert.rejects(findMainArtifact({ github: api(() => [run()], () => []), repo, sha: MAIN }), /unavailable.*no MSL snapshot/);
  await assert.rejects(findMainArtifact({ github: api(() => [run()], () => [artifact({ expired: true })]), repo, sha: MAIN }), /expired; rebase/);
  let time = 0;
  await assert.rejects(findMainArtifact({ github: api(() => [run({ status: 'queued' })], () => []), repo,
    sha: MAIN, now: () => time, sleep: async ms => { time += ms; }, pollMs: 5, timeoutMs: 10 }), /pending.*bounded wait/);
  assert.equal(time, 10);
  await assert.rejects(findMainArtifact({ github: api(() => { throw Error('403'); }, () => []), repo, sha: MAIN }), /403/);
});

test('only a completed main without a usable snapshot resolves to unavailable; every other failure throws', async () => {
  assert.deepEqual(await resolveMainArtifact({ github: api(() => [run()], () => [artifact()]), repo, sha: MAIN }),
    { artifact: binding });
  assert.deepEqual(await resolveMainArtifact({ github: api(() => [run()], () => []), repo, sha: MAIN }),
    { unavailable: 'main baseline unavailable for ' + MAIN + ': main CI produced no MSL snapshot; rebase onto main' });
  assert.match((await resolveMainArtifact({ github: api(() => [run()], () => [artifact({ expired: true })]), repo,
    sha: MAIN })).unavailable, /expired; rebase/);
  let time = 0;
  await assert.rejects(resolveMainArtifact({ github: api(() => [run({ status: 'queued' })], () => []), repo,
    sha: MAIN, now: () => time, sleep: async ms => { time += ms; }, pollMs: 5, timeoutMs: 10 }), /pending.*bounded wait/);
  await assert.rejects(resolveMainArtifact({ github: api(() => { throw Error('403'); }, () => []), repo, sha: MAIN }), /403/);
  await assert.rejects(resolveMainArtifact({ github: api(() => [run()], () => [artifact({ workflow_run: { head_sha: HEAD } })]),
    repo, sha: MAIN }), /artifact workflow source differs/);
  await assert.rejects(resolveMainArtifact({ github: api(() => [], () => []), repo, sha: MAIN, timeoutMs: 0 }), /baseline pending/);
});

test('a cancelled main run still requires its own snapshot', async () => {
  const superseded = run({ conclusion: 'cancelled' });
  await assert.rejects(findMainArtifact({ github: api(() => [superseded], () => []), repo, sha: MAIN }),
    new RegExp(MAIN + '.*main CI produced no MSL snapshot'));
  assert.deepEqual(await findMainArtifact({ github: api(() => [superseded], () => [artifact()]), repo, sha: MAIN }), binding);
});

function job(ci, name) {
  const start = ci.indexOf('\n  ' + name + ':\n');
  assert.ok(start >= 0, 'job ' + name);
  const rest = ci.slice(start + 1);
  const next = rest.slice(1).search(/\n  [a-z0-9-]+:\n/);
  return next < 0 ? rest : rest.slice(0, next + 1);
}

test('one PR-only lookup binds tested main for the shards and the strict comparison', () => {
  const ci = fs.readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');
  const lookup = job(ci, 'msl-tested-main');
  // Runs only for a pull request, in parallel with the shared MSL build.
  assert.match(lookup, /\n    if: github\.event\.action != 'closed' && github\.event_name == 'pull_request'\n/);
  assert.doesNotMatch(lookup, /\n    needs:/);
  assert.match(lookup, /helper\.testedMainSha\(process\.env\.CI_SOURCE_SHA, parents\)/);
  assert.match(lookup, /timeoutMs: helper\.TESTED_MAIN_WAIT_MS/);
  // It never fails: every outcome is a state with its reason.
  assert.match(lookup, /\} catch \(error\) \{[\s\S]*core\.setOutput\('state', 'error'\)/);
  assert.doesNotMatch(lookup, /core\.setFailed/);
  for (const output of ['state', 'reason', 'sha', 'run-id', 'artifact-id']) {
    assert.match(lookup, new RegExp(output + ': \\$\\{\\{ steps\\.lookup\\.outputs\\.' + output + ' \\}\\}'));
  }
  const timeout = Number(lookup.match(/timeout-minutes: (\d+)/)[1]);
  assert.ok(TESTED_MAIN_WAIT_MS < timeout * 60 * 1000, 'the wait ends inside the lookup job');

  // Both consumers need it, and still run on a push, where it is skipped.
  for (const name of ['msl-shards', 'msl-merge']) {
    const consumer = job(ci, name);
    assert.match(consumer, /needs: \[nix-build-msl, msl-tested-main[\],]/, name);
    assert.match(consumer, /needs\.msl-tested-main\.result == 'success' \|\| needs\.msl-tested-main\.result == 'skipped'/, name);
    assert.match(consumer, /!cancelled\(\)/, name);
  }
  // The push path does not depend on the lookup.
  const publishStart = ci.indexOf('- name: Record full main MSL snapshot');
  const publish = ci.slice(publishStart, ci.indexOf('\n\n', publishStart));
  assert.match(publish, /recordMainSnapshot/);
  assert.doesNotMatch(publish, /msl-tested-main/);
});

/// Evaluate a job's `if: ${{ ... }}` for one event and set of upstream results,
/// with the GitHub expression operators this workflow uses.
function jobRuns(ci, name, { event, action, needs = {}, cancelled = false }) {
  const expression = job(ci, name).match(/\n    if: (.+)\n/)[1].replace(/^\$\{\{ (.*) \}\}$/, '$1');
  const js = expression
    .replace(/!cancelled\(\)/g, String(!cancelled))
    .replace(/github\.event_name/g, JSON.stringify(event))
    .replace(/github\.event\.action/g, JSON.stringify(action ?? null))
    .replace(/needs\.([a-z0-9-]+)\.result/g, (_, job) => JSON.stringify(needs[job] ?? 'skipped'))
    .replace(/==/g, '===').replace(/!===/g, '!==').replace(/'/g, '"');
  return new Function('return ' + js)();
}

test('job conditions: closed PRs skip everything, pushes skip only the lookup, merge needs green shards', () => {
  const ci = fs.readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');
  const green = { 'nix-build-msl': 'success', 'msl-tested-main': 'success', 'msl-shards': 'success' };
  // A pull request runs the lookup, the shards and the merge.
  assert.equal(jobRuns(ci, 'msl-tested-main', { event: 'pull_request', action: 'synchronize' }), true);
  assert.equal(jobRuns(ci, 'msl-shards', { event: 'pull_request', action: 'synchronize', needs: green }), true);
  assert.equal(jobRuns(ci, 'msl-merge', { event: 'pull_request', action: 'synchronize', needs: green }), true);
  // Closing a pull request only cancels the old run: nothing here runs.
  for (const name of ['msl-tested-main', 'msl-shards', 'msl-merge']) {
    assert.equal(jobRuns(ci, name, { event: 'pull_request', action: 'closed', needs: green }), false, name);
  }
  // A push to main skips the lookup and still runs the shards and the merge.
  const push = { ...green, 'msl-tested-main': 'skipped' };
  assert.equal(jobRuns(ci, 'msl-tested-main', { event: 'push' }), false);
  assert.equal(jobRuns(ci, 'msl-shards', { event: 'push', needs: push }), true);
  assert.equal(jobRuns(ci, 'msl-merge', { event: 'push', needs: push }), true);
  // The merge still requires every shard to succeed, on either path.
  for (const [event, needs] of [['pull_request', green], ['push', push]]) {
    assert.equal(jobRuns(ci, 'msl-merge', { event, action: 'synchronize',
      needs: { ...needs, 'msl-shards': 'failure' } }), false, event);
  }
  // A failed build or a cancelled run starts neither consumer.
  for (const name of ['msl-shards', 'msl-merge']) {
    assert.equal(jobRuns(ci, name, { event: 'push', needs: { ...push, 'nix-build-msl': 'failure' } }), false, name);
    assert.equal(jobRuns(ci, name, { event: 'push', needs: push, cancelled: true }), false, name);
  }
});

test('the parity run and its refresh cover the same complete set of stripes', () => {
  const ci = fs.readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');
  const shards = job(ci, 'msl-shards');
  const indices = JSON.parse(shards.match(/^ +shard: (\[.*\])$/m)[1]);
  assert.ok(indices.length > 0);
  assert.deepEqual(indices, indices.map((_, i) => i + 1));
  const stripe = '${{ matrix.shard }}/${{ strategy.job-total }}';
  const runs = [...shards.matchAll(/^ +--shard (.*?) \\$/gm)];
  assert.deepEqual(runs.map(match => match[1]), [stripe, stripe]);
});

test('imported tools stay under the build directory while shards record source provenance', () => {
  const ci = fs.readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');
  const shards = job(ci, 'msl-shards');
  const links = new Map([...shards.matchAll(/link-imported-nix-output\.sh (\S+) (\S+)/g)]
    .map(([, name, link]) => [name, link]));
  for (const name of ['openmodelica-cli', 'msl-artifacts']) {
    assert.match(links.get(name), /^target\//, name);
  }
  assert.ok(shards.includes('$PWD/' + links.get('openmodelica-cli') + '/bin" >> "$GITHUB_PATH"'));
  assert.ok(shards.includes('MSL_BIN=$PWD/' + links.get('msl-artifacts') + '/bin" >> "$GITHUB_ENV"'));
  const binaries = [...shards.matchAll(/--prebuilt-\S+ "([^"]+)"/g)].map(match => match[1]);
  assert.deepEqual(binaries, Array(3).fill(['$MSL_BIN/msl_tests', '$MSL_BIN/rumoca-worker',
    '$MSL_BIN/rumoca-sim-worker']).flat());
});

test('each shard re-measures on its own runner from the one lookup', () => {
  const ci = fs.readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');
  const shards = job(ci, 'msl-shards');
  assert.doesNotMatch(shards, /resolveMainArtifact|findMainArtifact/);
  const download = shards.slice(shards.indexOf('- name: Download tested main results for re-measurement'),
    shards.indexOf('- name: Re-measure watchdog kills on this runner'));
  assert.match(download, /needs\.msl-tested-main\.outputs\.state == 'found'/);
  assert.match(download, /helper\.downloadMainArtifact\(\{ github, repo: context\.repo, dir: 'target\/msl\/remeasure-main'/);
  for (const output of ['sha', 'run-id', 'artifact-id']) {
    assert.match(download, new RegExp(': \\$\\{\\{ needs\\.msl-tested-main\\.outputs\\.' + output + ' \\}\\}'), output);
  }
  const remeasure = shards.slice(shards.indexOf('- name: Re-measure watchdog kills on this runner'),
    shards.indexOf('- name: Upload shard results'));
  assert.match(remeasure, /TESTED_MAIN_AVAILABLE: \$\{\{ needs\.msl-tested-main\.outputs\.state == 'found' \}\}/);
  assert.match(remeasure, /TESTED_MAIN_UNAVAILABLE_REASON: \$\{\{ needs\.msl-tested-main\.outputs\.reason \}\}/);
  assert.match(remeasure, /TESTED_MAIN_SHA: \$\{\{ needs\.msl-tested-main\.outputs\.sha \}\}/);
  assert.match(remeasure, /--tested-main-unavailable/);
  assert.match(remeasure, /--tested-main-sha "\$TESTED_MAIN_SHA" --tested-main-run-id "\$TESTED_MAIN_RUN_ID"/);
  // The shard's own budget is unchanged.
  assert.match(remeasure, /MSL_JOB_STARTED \+ 45 \* 60/);
  assert.match(remeasure, /MSL_JOB_STARTED \+ 55 \* 60/);
  const upload = ci.slice(ci.indexOf('- name: Upload shard results'), ci.indexOf('  msl-merge:'));
  assert.match(upload, /if: \$\{\{ always\(\) \}\}/);
});

test('the PR-vs-main download and validation depend on a successful required lookup', () => {
  const ci = fs.readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');
  const merge = ci.slice(ci.indexOf('- name: Resolve tested main baseline'),
    ci.indexOf('- name: Download tested main MSL snapshot'));
  assert.match(merge, /needs\.msl-tested-main\.outputs\.state/);
  assert.doesNotMatch(merge, /resolveMainArtifact|findMainArtifact/);
  assert.doesNotMatch(merge, /continue-on-error|core\.notice\(/);
  assert.match(merge, /helper\.writeBaselineFailure\(/);
  assert.match(merge, /core\.setFailed\(message\)/);
  const download = ci.slice(ci.indexOf('- name: Download tested main MSL snapshot'),
    ci.indexOf('- name: Validate tested main MSL snapshot'));
  const validate = ci.slice(ci.indexOf('- name: Validate tested main MSL snapshot'),
    ci.indexOf('- name: Generate MSL PR summary comment'));
  for (const step of [download, validate]) {
    assert.match(step, /steps\.main-baseline\.outcome == 'success'/);
  }
  assert.match(download, /helper\.downloadMainArtifact\(\{ github, repo: context\.repo, dir: 'target\/msl\/pr-main-baseline'/);
  assert.match(validate, /MAIN_DOWNLOAD_OUTCOME: \$\{\{ steps\.main-download\.outcome \}\}/);
});

test('every tested-main report is downloaded by its exact ID, never through download-artifact', () => {
  const ci = fs.readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');
  // download-artifact lists only the latest artifact of each name, even for
  // `artifact-ids`, so a same-name rerun would hide the bound report.
  assert.doesNotMatch(ci, /artifact-ids:/);
  const downloads = ci.split('\n      - ').filter(step => step.startsWith('name: Download')
    && /(msl-tested-main|main-baseline)\.outputs\.artifact-id/.test(step));
  assert.deepEqual(downloads.map(step => step.split('\n')[0]), [
    'name: Download tested main results for re-measurement',
    'name: Download tested main MSL snapshot',
  ]);
  for (const step of downloads) {
    assert.match(step, /uses: actions\/github-script@v8/);
    assert.match(step, /helper\.downloadMainArtifact\(/);
  }
});

/// Run one github-script step of ci.yml in a scratch checkout holding the
/// helper, with a fake GitHub API and environment; returns its outputs.
function executeStep(t, { from, to, runs, artifacts, env = {} }) {
  const ci = fs.readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');
  const step = ci.split(from)[1].split(to)[0];
  const script = step.split('          script: |\n')[1].split('\n').map(line => line.slice(12)).join('\n');
  const root = directory(t, snapshot());
  const helper = path.join(root, '.github/scripts/msl-main-baseline.mjs');
  fs.mkdirSync(path.dirname(helper), { recursive: true });
  fs.copyFileSync(new URL('./msl-main-baseline.mjs', import.meta.url), helper);
  const result = spawnSync(process.execPath, ['--input-type=commonjs', '-e', `
    const run = Object.getPrototypeOf(async function () {}).constructor;
    const outputs = {};
    const core = {
      info() {}, warning() {}, setOutput(key, value) { outputs[key] = value; },
      setFailed(error) { process.stderr.write(error); process.exitCode = 1; },
    };
    const github = {
      rest: { actions: { listWorkflowRuns: 'runs', listWorkflowRunArtifacts: 'artifacts' } },
      async paginate(method) {
        const runs = ${JSON.stringify(runs)};
        if (runs === 'throw') throw new Error('403 forbidden');
        return method === 'runs' ? runs : ${JSON.stringify(artifacts)};
      },
    };
    const workflowRequire = name => name === 'child_process' ? {
      execFileSync() { return ${JSON.stringify([MERGE, MAIN, HEAD].join(' '))}; },
    } : require(name);
    run('require', 'core', 'github', 'context', ${JSON.stringify(script)})(
      workflowRequire, core, github, { repo: ${JSON.stringify(repo)} },
    ).then(() => console.log(JSON.stringify(outputs)));
  `], { cwd: root, encoding: 'utf8', env: { ...process.env, CI_SOURCE_SHA: MERGE, ...env } });
  return { ...result, outputs: result.stdout ? JSON.parse(result.stdout) : undefined, root };
}

test('executed lookup never fails: found, unavailable and error are states with reasons', t => {
  const lookup = { from: '      - name: Look up tested main\'s MSL report', to: '\n  # ====' };
  const present = executeStep(t, { ...lookup, runs: [run()], artifacts: [artifact()] });
  assert.equal(present.status, 0, present.stderr);
  assert.deepEqual(present.outputs, { sha: MAIN, state: 'found', 'run-id': 7, 'artifact-id': 9 });
  const missing = executeStep(t, { ...lookup, runs: [run()], artifacts: [] });
  assert.equal(missing.status, 0, missing.stderr);
  assert.equal(missing.outputs.state, 'unavailable');
  assert.match(missing.outputs.reason, new RegExp(MAIN + '.*no MSL snapshot'));
  const denied = executeStep(t, { ...lookup, runs: 'throw', artifacts: [] });
  assert.equal(denied.status, 0, denied.stderr);
  assert.deepEqual(denied.outputs, { sha: MAIN, state: 'error', reason: '403 forbidden' });
  const foreign = executeStep(t, { ...lookup, runs: [run()], artifacts: [artifact({ workflow_run: { head_sha: HEAD } })] });
  assert.equal(foreign.outputs.state, 'error');
  assert.match(foreign.outputs.reason, /artifact workflow source differs/);
});

test('executed strict comparison binds a found report and fails explicitly otherwise', t => {
  const resolve = { from: '      - name: Resolve tested main baseline', to: '      - name: Download tested main MSL snapshot',
    runs: [], artifacts: [] };
  const found = executeStep(t, { ...resolve, env: { TESTED_MAIN_STATE: 'found', TESTED_MAIN_SHA: MAIN,
    TESTED_MAIN_RUN_ID: '7', TESTED_MAIN_ARTIFACT_ID: '9' } });
  assert.equal(found.status, 0, found.stderr);
  assert.deepEqual(found.outputs, { sha: MAIN, 'run-id': '7', 'artifact-id': '9' });
  for (const [state, reason, shown] of [
    ['unavailable', 'main baseline unavailable for ' + MAIN + ': main CI produced no MSL snapshot', /tested main lookup unavailable: .*no MSL snapshot/],
    ['error', 'main baseline pending for ' + MAIN + ': bounded wait expired', /tested main lookup error: main baseline pending.*bounded wait expired/],
    ['', '', /tested main lookup did not run \(state missing\)/],
  ]) {
    const failed = executeStep(t, { ...resolve, env: { TESTED_MAIN_STATE: state, TESTED_MAIN_REASON: reason,
      TESTED_MAIN_SHA: state ? MAIN : '' } });
    assert.equal(failed.status, 1, state + ': ' + failed.stderr);
    assert.match(failed.stderr, shown);
    const note = fs.readFileSync(path.join(failed.root, 'target/msl/results/msl_pr_comment.md'), 'utf8');
    assert.ok(note.startsWith(marker), note);
    assert.match(note, /🔴 No PR-vs-main deltas/);
    if (state) assert.match(note, new RegExp('tested main lookup ' + state));
  }
});

test('a late report arrives after the old ten-minute wait and before the bound', async () => {
  let time = 0, polls = 0;
  const minute = 60 * 1000;
  const github = api(() => [run({ status: 'in_progress' })], () => (++polls * 15 * 1000 > 40 * minute ? [artifact()] : []));
  const found = await resolveMainArtifact({ github, repo, sha: MAIN, timeoutMs: TESTED_MAIN_WAIT_MS,
    now: () => time, sleep: async ms => { time += ms; } });
  assert.deepEqual(found, { artifact: binding });
  assert.ok(time > 10 * minute && time < TESTED_MAIN_WAIT_MS, String(time));
});

test('rerun artifact lookup does not confuse an expired attempt with the available exact run', async () => {
  const github = api(() => [run({ id: 8 }), run()], id => id === 8 ? [artifact({ expired: true })] : [artifact()]);
  assert.deepEqual(await findMainArtifact({ github, repo, sha: MAIN }), binding);
  await assert.rejects(findMainArtifact({ github: api(() => [run()], () => [artifact({ workflow_run: { head_sha: HEAD } })]),
    repo, sha: MAIN }), /artifact workflow source differs/);
});

test('main publication records every full measured snapshot, with no improvement requirement', t => {
  const dir = directory(t, snapshot());
  const manifest = recordMainSnapshot(dir, MAIN, 7);
  assert.equal(manifest.sha, MAIN);
  assert.equal(manifest.runId, 7);
  assert.equal(Object.keys(manifest.payloads).length, 2);
  assert.match(readMainBaseline(dir, binding).provenance, /payload-hash manifest/);
  recordMainSnapshot(dir, MAIN, 7); // Equal counts still publish, unlike a ratchet.
});

test('pre-cutover main artifact is admitted only with both exact embedded commits', t => {
  const dir = directory(t, snapshot());
  assert.match(readMainBaseline(dir, binding).provenance, /Actions push\/main/);
  const data = snapshot();
  data.results.git_commit = HEAD;
  assert.throws(() => readMainBaseline(directory(t, data), binding), /model results are not/);
  data.results.git_commit = MAIN;
  data.quality.git_commit = HEAD;
  assert.throws(() => readMainBaseline(directory(t, data), binding), /quality snapshot is not/);
  assert.throws(() => readMainBaseline(path.join(dir, 'missing'), binding), /ENOENT/);
});

test('partial, unmeasured, duplicate and malformed result evidence refuses', t => {
  const bad = [data => { data.quality.run_scope = 'focused'; },
    data => { data.quality.partial = true; }, data => { data.quality.parity_measured = false; },
    data => { data.results.msl_version = 'other'; }, data => { data.results.model_results = []; },
    data => { data.results.model_results.push(row('Modelica.A')); },
    data => { data.results.model_results[0].is_balanced = 'true'; },
    data => { data.results.model_results[0].is_partial = 'false'; },
    data => { delete data.quality.sim_target_models; }];
  for (const mutate of bad) {
    const data = snapshot(); mutate(data);
    assert.throws(() => readFullSnapshot(directory(t, data), MAIN));
  }
});

test('manifest tampering and wrong run cannot bind current main', t => {
  const dir = directory(t, snapshot());
  recordMainSnapshot(dir, MAIN, 7);
  assert.throws(() => readMainBaseline(dir, { ...binding, runId: 8 }), /manifest run differs/);
  fs.appendFileSync(path.join(dir, 'msl_results.json'), ' ');
  assert.throws(() => readMainBaseline(dir, binding), /payload hash differs/);
});

test('one lost model fails even if a new success holds the aggregate count constant', () => {
  const base = snapshot(MAIN, [row('Modelica.A'), row('Modelica.B', 'sim_solver_fail')]);
  const head = snapshot(MERGE, [row('Modelica.A', 'sim_solver_fail'), row('Modelica.B')]);
  const comparison = compareModels(base, head);
  assert.deepEqual(comparison.counts.Simulated, { main: 1, current: 1 });
  assert.deepEqual(comparison.losses, [{ model: 'Modelica.A', stage: 'Simulated', status: 'sim_solver_fail' }]);
});

test('missing row and earlier-stage failures retain every lost stage', () => {
  const base = snapshot();
  const missing = compareModels(base, snapshot(MERGE, [row('Modelica.B')]));
  assert.equal(missing.losses.length, 7);
  assert.ok(missing.losses.every(loss => loss.model === 'Modelica.A' && loss.status === 'missing-result'));
  const failed = row('Modelica.A');
  Object.assign(failed, { phase_reached: 'Flatten', is_balanced: false, initial_balance_ok: false,
    ir_solve_seconds: null, ic_status: null, sim_status: null });
  assert.equal(compareModels(base, snapshot(MERGE, [failed, row('Modelica.B')])).losses.length, 7);
});

test('balance counts exclude partial and unsuccessful classes just as the producer does', () => {
  const eligible = row('Modelica.Eligible');
  const partial = { ...row('Modelica.Partial'), is_partial: true };
  const failed = { ...row('Modelica.Failed'), phase_reached: 'ToDae' };
  const base = snapshot(MAIN, [eligible, partial, failed]);
  const current = snapshot(MERGE, [eligible,
    { ...partial, is_balanced: false, initial_balance_ok: false },
    { ...failed, is_balanced: false, initial_balance_ok: false }]);
  const comparison = compareModels(base, current);
  assert.deepEqual(comparison.counts.Balanced, { main: 1, current: 1 });
  assert.deepEqual(comparison.counts['Initial balance'], { main: 1, current: 1 });
  assert.deepEqual(comparison.counts.Compiled, { main: 2, current: 2 });
  assert.deepEqual(comparison.losses, []);
  current.results.model_results[0] = { ...eligible, is_balanced: false, initial_balance_ok: false };
  assert.deepEqual(compareModels(base, current).losses.map(loss => loss.stage), ['Balanced', 'Initial balance']);
});

test('producer stage predicates distinguish IR and IC timeouts from completed simulations', () => {
  const base = snapshot(MAIN, [{ model_name: 'M', phase_reached: 'Success', timeout_phase: 'Sim', sim_status: 'sim_timeout' }]);
  const comparison = compareModels(base, snapshot(MERGE, [{ model_name: 'M', phase_reached: 'Success', timeout_phase: 'IC' }]));
  assert.deepEqual(comparison.counts['IR-Solve'], { main: 1, current: 1 });
  assert.deepEqual(comparison.losses.map(l => l.stage), ['IC solved']);
  assert.deepEqual(comparison.counts.Simulated, { main: 0, current: 0 });
});


function killed(model_name, timeout_phase) {
  return { ...row(model_name, timeout_phase === 'Sim' ? 'sim_timeout' : null), timeout_phase,
    ...(timeout_phase === 'Sim' ? {} : { ic_status: null }) };
}

const DC = 'Modelica.A';
const listed = { [DC]: { phase: 'Sim', cause: 'a known slowdown; fix in flight' } };

test('a listed final Sim kill is accepted; any other loss still fails', () => {
  const base = snapshot();
  const accepted = compareModels(base, snapshot(MERGE, [killed(DC, 'Sim'), row('Modelica.B')]), listed);
  assert.deepEqual(accepted.losses, []);
  assert.deepEqual(accepted.reviewed, [{ model: DC, stage: 'Simulated', status: 'sim_timeout',
    cause: 'a known slowdown; fix in flight' }]);
  assert.deepEqual(accepted.counts.Simulated, { main: 2, current: 1 });
  // The same kill of a model with no entry fails.
  const unlisted = compareModels(base, snapshot(MERGE, [row(DC), killed('Modelica.B', 'Sim')]), listed);
  assert.deepEqual(unlisted.losses.map(l => [l.model, l.stage]), [['Modelica.B', 'Simulated']]);
  assert.deepEqual(unlisted.reviewed, []);
  // The listed model killed in another stage, or failing without a kill, fails.
  const elsewhere = compareModels(base, snapshot(MERGE, [killed(DC, 'IC'), row('Modelica.B')]), listed);
  assert.deepEqual(elsewhere.losses.map(l => l.stage), ['IC solved', 'Simulated']);
  const crashed = compareModels(base, snapshot(MERGE, [row(DC, 'sim_solver_fail'), row('Modelica.B')]), listed);
  assert.deepEqual(crashed.losses.map(l => l.stage), ['Simulated']);
  // A missing row is never excused.
  assert.equal(compareModels(base, snapshot(MERGE, [row('Modelica.B')]), listed).losses.length, 7);
});

test('an IC entry accepts only the stages an IC kill costs', () => {
  const ic = { [DC]: { phase: 'IC', cause: '#1' } };
  const accepted = compareModels(snapshot(), snapshot(MERGE, [killed(DC, 'IC'), row('Modelica.B')]), ic);
  assert.deepEqual(accepted.losses, []);
  assert.deepEqual(accepted.reviewed.map(l => l.stage), ['IC solved', 'Simulated']);
  const balance = { ...killed(DC, 'IC'), is_balanced: false };
  assert.deepEqual(compareModels(snapshot(), snapshot(MERGE, [balance, row('Modelica.B')]), ic)
    .losses.map(l => l.stage), ['Balanced']);
});

test('the standing list is read from the checked-in file and refused when malformed', t => {
  const repoRoot = new URL('../..', import.meta.url).pathname;
  const checkedIn = readReviewedStageDrops(repoRoot);
  assert.ok(Object.values(checkedIn).every(entry => entry.cause.trim()));
  // Three entries: the Sim stage of the model whose outcome depends on the runner's CPU class, the
  // SimBuild stage of the model whose build now exceeds its budget, and the Solve stage of the model
  // whose lowering runs at the edge of its budget.
  assert.deepEqual(Object.entries(checkedIn).map(([model, entry]) => [model, entry.phase, entry.runner_class]),
    [['Modelica.Electrical.Analog.Examples.Lines.LightningSegmentedTransmissionLine', 'Sim', true],
      ['Modelica.Fluid.Examples.HeatExchanger.HeatExchangerSimulation', 'SimBuild', undefined],
      ['Modelica.Magnetic.FundamentalWave.Examples.BasicMachines.InductionMachines.ComparisonPolyphase.IMC_DOL_CommonLeakage',
        'Solve', undefined]]);
  const root = fs.mkdtempSync(path.join(os.tmpdir(), 'msl-stage-drops-test-'));
  t.after(() => fs.rmSync(root, { recursive: true, force: true }));
  assert.deepEqual(readReviewedStageDrops(root), {});
  const write = list => {
    fs.mkdirSync(path.dirname(path.join(root, STAGE_DROPS_FILE)), { recursive: true });
    fs.writeFileSync(path.join(root, STAGE_DROPS_FILE), JSON.stringify(list));
  };
  const entry = fields => ({ schema_version: 1, stage_drops: { M: fields } });
  write(entry({ phase: 'Sim', cause: '#1' }));
  assert.deepEqual(readReviewedStageDrops(root), { M: { phase: 'Sim', cause: '#1' } });
  for (const [fields, why] of [[{ phase: 'Sim', cause: ' ' }, /no cause/], [{ phase: 'Sim' }, /unexpected fields/],
    [{ phase: 'Flatten', cause: '#1' }, /not reviewable/], [{ phase: 'Sim', cause: '#1', reason: 'x' }, /unexpected fields/],
    [{ phase: 'Sim', cause: '#1', runner_class: 'yes' }, /runner_class/], [{ phase: 'IC', cause: '#1', runner_class: true }, /runner_class/]]) {
    write(entry(fields));
    assert.throws(() => readReviewedStageDrops(root), why);
  }
  write({ schema_version: 2, stage_drops: {} });
  assert.throws(() => readReviewedStageDrops(root), /unsupported schema/);
});
test('changed corpus/reference/schema context fails explicitly', () => {
  for (const key of ['msl_version', 'omc_version', 'quality_gate_version', 'sim_target_models']) {
    const current = snapshot(MERGE); current.quality[key] = 'changed';
    assert.throws(() => compareModels(snapshot(), current), /incomparable main baseline context/);
  }
  const older = snapshot(MERGE); older.quality.quality_gate_version = snapshot().quality.quality_gate_version - 1;
  assert.throws(() => compareModels(snapshot(), older), /quality_gate_version .* is below main's/);
});

test('a raised quality gate version is compared model by model and reported', () => {
  const main = snapshot(), version = main.quality.quality_gate_version;
  const same = compareModels(main, snapshot(MERGE));
  assert.equal(same.gateVersionRaised, undefined);
  assert.doesNotMatch(renderMainComparison({ sha: MAIN, runId: 7, artifactId: 9 }, same, 'p'), /raises the quality gate/);
  const raised = snapshot(MERGE, [row('Modelica.A', 'sim_solver_fail'), row('Modelica.B')]);
  raised.quality.quality_gate_version = version + 1;
  const comparison = compareModels(main, raised);
  assert.deepEqual(comparison.gateVersionRaised, { main: version, current: version + 1 });
  assert.deepEqual(comparison.losses.map(loss => [loss.model, loss.stage]), [['Modelica.A', 'Simulated']]);
  assert.match(renderMainComparison({ sha: MAIN, runId: 7, artifactId: 9 }, comparison, 'p'),
    new RegExp('raises the quality gate from v' + version + ' to v' + (version + 1)));
});

test('actual comment pipeline prints exact main, flags the lost model and preserves full report', t => {
  const base = directory(t, snapshot());
  recordMainSnapshot(base, MAIN, 7);
  const current = directory(t, snapshot(MERGE, [row('Modelica.A', 'sim_solver_fail'), row('Modelica.B')]));
  fs.writeFileSync(path.join(current, 'msl_pr_comment.md'), marker + '\n### Existing quality details\n');
  const comparison = compareAndAnnotate({ baselineDir: base, resultsDir: current, binding, currentSha: MERGE });
  assert.equal(comparison.losses.length, 1);
  const comment = fs.readFileSync(path.join(current, 'msl_pr_comment.md'), 'utf8');
  assert.ok(comment.startsWith(marker));
  assert.ok(comment.includes('vs main at ' + String.fromCharCode(96) + MAIN));
  assert.match(comment, /🔴 Model regression/);
  assert.match(comment, /Modelica.A/);
  assert.match(comment, /Existing quality details/);
  assert.equal(JSON.parse(fs.readFileSync(path.join(current, 'msl_main_comparison.json'))).losses.length, 1);
});

test('missing baseline writes red unavailable status without stale counts', t => {
  const dir = directory(t, snapshot(MERGE));
  writeBaselineFailure(dir, 'main baseline pending', MAIN);
  const text = fs.readFileSync(path.join(dir, 'msl_pr_comment.md'), 'utf8');
  assert.ok(text.startsWith(marker));
  assert.match(text, /No PR-vs-main deltas/);
  assert.match(text, /main baseline pending/);
  assert.doesNotMatch(text, /quality gate v14|Δ\+|Compiled \|/);
});

test('executed Actions comparison step fails red on loss and passes equal results or a listed kill', t => {
  const workflow = fs.readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');
  const script = workflow.split('      - name: Check PR model losses against tested main')[1]
    .split('      - name: Publish MSL PR summary comment')[0].split('          script: |\n')[1]
    .split('\n').map(line => line.slice(12)).join('\n');
  const cases = { equal: [row('Modelica.A'), null, false], solverFail: [row('Modelica.A', 'sim_solver_fail'), null, true],
    listedKill: [killed('Modelica.A', 'Sim'), 'Modelica.A', false], unlistedKill: [killed('Modelica.A', 'Sim'), 'Modelica.B', true] };
  for (const [name, [changed, listedModel, loss]] of Object.entries(cases)) {
    const root = directory(t, snapshot());
    const base = path.join(root, 'target/msl/pr-main-baseline');
    const current = path.join(root, 'target/msl/results');
    fs.mkdirSync(base, { recursive: true }); fs.mkdirSync(current, { recursive: true });
    for (const [dir, data] of [[base, snapshot()], [current, snapshot(MERGE, [changed, row('Modelica.B')])]]) {
      fs.writeFileSync(path.join(dir, 'msl_quality_current.json'), JSON.stringify(data.quality));
      fs.writeFileSync(path.join(dir, 'msl_results.json'), JSON.stringify(data.results));
    }
    if (listedModel) {
      fs.mkdirSync(path.dirname(path.join(root, STAGE_DROPS_FILE)), { recursive: true });
      fs.writeFileSync(path.join(root, STAGE_DROPS_FILE), JSON.stringify({ schema_version: 1,
        stage_drops: { [listedModel]: { phase: 'Sim', cause: 'a known slowdown; fix in flight' } } }));
    }
    fs.writeFileSync(path.join(current, 'msl_pr_comment.md'), marker + '\nCurrent report\n');
    const helper = path.join(root, '.github/scripts/msl-main-baseline.mjs');
    fs.mkdirSync(path.dirname(helper), { recursive: true });
    fs.copyFileSync(new URL('./msl-main-baseline.mjs', import.meta.url), helper);
    const runner = path.join(root, 'runner.cjs');
    fs.writeFileSync(runner, 'const core={setFailed(m){console.error(m);process.exitCode=1}};'
      + '(async()=>{const F=Object.getPrototypeOf(async function(){}).constructor;'
      + 'await new F("require","core",' + JSON.stringify(script) + ')(require,core)})()'
      + '.catch(e=>{console.error(e);process.exitCode=1});');
    const result = spawnSync(process.execPath, [runner], { cwd: root, encoding: 'utf8',
      env: { ...process.env, CI_SOURCE_SHA: MERGE, MAIN_BASELINE_SHA: MAIN,
        MAIN_BASELINE_RUN_ID: '7', MAIN_BASELINE_ARTIFACT_ID: '9' } });
    assert.equal(result.status, loss ? 1 : 0, name + ': ' + result.stderr);
    const comment = fs.readFileSync(path.join(current, 'msl_pr_comment.md'), 'utf8');
    assert.match(comment, loss ? /🔴 Model regression/ : /No previously successful/);
    if (loss) assert.match(result.stderr, /Model regression vs tested main: 1/);
    if (name === 'listedKill') assert.match(comment, /Accepted by the reviewed stage-drop list[\s\S]*a known slowdown/);
  }
});

test('rapid main pushes keep separate measurement groups and deployment remains serialized', () => {
  const workflow = fs.readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');
  const concurrency = workflow.split('\nconcurrency:\n')[1].split('\npermissions:')[0];
  const groupExpression = concurrency.match(/^  group: \$\{\{ github\.workflow \}\}-\$\{\{ (.+) \}\}$/m)[1];
  const cancelExpression = concurrency.match(/^  cancel-in-progress: \$\{\{ (.+) \}\}$/m)[1];
  const format = (template, ...args) => template.replace(/\{(\d+)\}/g, (_, index) => args[index]);
  const group = new Function('github', 'format', 'return ' + groupExpression);
  const cancel = new Function('github', 'return ' + cancelExpression);
  const first = { event_name: 'push', ref: 'refs/heads/main', ref_name: 'main', sha: MAIN };
  const second = { ...first, sha: HEAD };
  assert.equal(group(first, format), 'main-' + MAIN);
  assert.equal(group(second, format), 'main-' + HEAD);
  assert.equal(cancel(first), false);
  assert.equal(cancel(second), false);

  const fork = { ...second, event_name: 'pull_request', event: { pull_request: { number: 42 } } };
  assert.equal(group(fork, format), 'pr-42');
  assert.equal(group({ ...fork, sha: MERGE }, format), 'pr-42');
  assert.equal(cancel(fork), true);

  const deploy = workflow.split('\n  deploy-pages:\n')[1].split('\n  deploy-cloudflare:\n')[0];
  assert.match(deploy, /concurrency:\n      group: deploy-pages\n      cancel-in-progress: false/);
  assert.match(deploy, /Check whether the main build is still current[\s\S]*if: steps\.main-head\.outputs\.superseded != 'true'/);
});

test('CI publishes every complete measured main snapshot and retains PR failure comments', () => {
  const workflow = fs.readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');
  const summary = workflow.split('- name: Generate MSL PR summary comment')[1].split('- name: Check PR model losses')[0];
  assert.match(summary, /--baseline target\/msl\/pr-main-baseline\/msl_quality_current.json/);
  assert.doesNotMatch(summary, /crates\/rumoca-test-msl|target\/msl\/baselines|if \[\[/);
  assert.match(workflow, /Record full main MSL snapshot\n\s+if:.*always\(\)/);
  assert.match(workflow, /retention-days:.*90 \|\| 7/);
  assert.match(workflow, /const body = report.startsWith\(marker\)/);
});

test('executed summary step never selects v14, even when that file exists and main is missing', t => {
  const workflow = fs.readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');
  const script = workflow.split('      - name: Generate MSL PR summary comment')[1]
    .split('      - name: Check PR model losses against tested main')[0].split('        run: |\n')[1]
    .split('\n').map(line => line.slice(10)).join('\n');
  const root = directory(t, snapshot());
  const current = path.join(root, 'target/msl/results/msl_quality_current.json');
  const main = path.join(root, 'target/msl/pr-main-baseline/msl_quality_current.json');
  const stale = path.join(root, 'crates/rumoca-test-msl/tests/msl_tests/msl_quality_baseline.json');
  const binary = path.join(root, 'result-msl-artifacts/bin/rumoca-msl-tools');
  for (const file of [current, main, stale, binary]) fs.mkdirSync(path.dirname(file), { recursive: true });
  for (const file of [current, main, stale]) fs.writeFileSync(file, '{}');
  fs.writeFileSync(binary, '#!/usr/bin/env node\nrequire("fs").writeFileSync("ARGS.json",JSON.stringify(process.argv.slice(2)))\n', { mode: 0o755 });
  const result = spawnSync('bash', ['-c', script], { cwd: root, encoding: 'utf8' });
  assert.equal(result.status, 0, result.stderr);
  assert.deepEqual(JSON.parse(fs.readFileSync(path.join(root, 'ARGS.json'))), [
    'pr-comment', '--results-dir', 'target/msl/results', '--baseline',
    'target/msl/pr-main-baseline/msl_quality_current.json',
  ]);
  fs.unlinkSync(main); fs.unlinkSync(path.join(root, 'ARGS.json'));
  const missing = spawnSync('bash', ['-c', script], { cwd: root, encoding: 'utf8' });
  assert.notEqual(missing.status, 0);
  assert.equal(fs.existsSync(path.join(root, 'ARGS.json')), false);
  assert.equal(fs.existsSync(stale), true);
});

/// A zip holding `files`, its sha256 digest as GitHub issues it, and the bytes.
function report(t, files) {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'msl-main-artifact-'));
  t.after(() => fs.rmSync(dir, { recursive: true, force: true }));
  for (const [name, text] of Object.entries(files)) fs.writeFileSync(path.join(dir, name), text);
  execFileSync('zip', ['-q', '-X', 'report.zip', ...Object.keys(files)], { cwd: dir });
  const bytes = fs.readFileSync(path.join(dir, 'report.zip'));
  return { bytes, digest: 'sha256:' + createHash('sha256').update(bytes).digest('hex') };
}

/// The artifact REST endpoints over `artifacts`, each `{ meta, bytes }` by ID.
function artifactApi(artifacts) {
  const calls = [];
  const by = id => {
    const found = artifacts.find(a => a.meta.id === id);
    if (!found) throw new Error('404 artifact ' + id);
    return found;
  };
  return { calls, rest: { actions: {
    getArtifact: async ({ artifact_id }) => { calls.push(['get', artifact_id]); return { data: by(artifact_id).meta }; },
    downloadArtifact: async ({ artifact_id, archive_format }) => {
      calls.push(['download', artifact_id, archive_format]);
      const { bytes } = by(artifact_id);
      return { data: bytes.buffer.slice(bytes.byteOffset, bytes.byteOffset + bytes.byteLength) };
    },
  } } };
}

test('a same-name rerun report cannot replace the exact report the PR bound', async t => {
  // One workflow run of main holds two reports of the same name: the first
  // attempt's, which the lookup bound, and a rerun's newer one.
  const first = report(t, { 'msl_results.json': '{"attempt":1}' });
  const rerun = report(t, { 'msl_results.json': '{"attempt":2}' });
  const meta = (id, { digest }) => ({ id, name: ARTIFACT_NAME, expired: false, digest,
    workflow_run: { id: 7, head_sha: MAIN } });
  const github = artifactApi([
    { meta: meta(16792202223, rerun), bytes: rerun.bytes },
    { meta: meta(16772268686, first), bytes: first.bytes },
  ]);
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'msl-main-download-'));
  t.after(() => fs.rmSync(dir, { recursive: true, force: true }));
  const bound = await downloadMainArtifact({ github, repo, dir,
    binding: { sha: MAIN, runId: '7', artifactId: '16772268686' } });
  assert.deepEqual(bound, { sha: MAIN, runId: 7, artifactId: 16772268686 });
  assert.equal(fs.readFileSync(path.join(dir, 'msl_results.json'), 'utf8'), '{"attempt":1}');
  assert.deepEqual(fs.readdirSync(dir), ['msl_results.json']);
  assert.deepEqual(github.calls, [['get', 16772268686], ['download', 16772268686, 'zip']]);
});

test('the exact download refuses another run, source, name, expiry or digest', async t => {
  const good = report(t, { 'msl_results.json': '{}' });
  const base = { id: 9, name: ARTIFACT_NAME, expired: false, digest: good.digest,
    workflow_run: { id: 7, head_sha: MAIN } };
  for (const [meta, bytes, refusal] of [
    [{ ...base, workflow_run: { id: 8, head_sha: MAIN } }, good.bytes, /artifact run differs/],
    [{ ...base, workflow_run: { id: 7, head_sha: HEAD } }, good.bytes, /workflow source differs/],
    [{ ...base, name: 'other-report' }, good.bytes, /not the MSL report/],
    [{ ...base, expired: true }, good.bytes, /expired/],
    [{ ...base, digest: undefined }, good.bytes, /no sha256 digest/],
    [base, Buffer.concat([good.bytes, Buffer.from('x')]), /differs from its digest/],
  ]) {
    const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'msl-main-download-'));
    t.after(() => fs.rmSync(dir, { recursive: true, force: true }));
    await assert.rejects(downloadMainArtifact({ github: artifactApi([{ meta, bytes }]), repo, dir,
      binding: { sha: MAIN, runId: 7, artifactId: 9 } }), refusal);
    assert.equal(fs.existsSync(path.join(dir, 'msl_results.json')), false);
  }
  await assert.rejects(downloadMainArtifact({ github: artifactApi([]), repo, dir: os.tmpdir(),
    binding: { sha: MAIN, runId: 7, artifactId: 'latest' } }), /invalid main artifact ID/);
});

test('standalone transition keeps compiler checks and compares the exact simulation roster', () => {
  const partial = { ...row('Template', null), is_partial: true, ic_status: null };
  const main = snapshot(MAIN, [partial, row('Example')]);
  main.results.sim_target_models = ['Template', 'Example'];
  const current = structuredClone(main);
  current.quality.standalone_exclusions = { Template: { reason: 'partial' } };
  current.quality.sim_target_models = 1;
  current.results.sim_target_models = ['Example'];
  current.results.model_results[0].ir_solve_seconds = null;
  const result = compareModels(main, current);
  assert.deepEqual(result.losses, []);
  assert.deepEqual(result.counts['IR-Solve'], { main: 1, current: 1 });
  assert.deepEqual(result.counts.Compiled, { main: 2, current: 2 });
  const broken = structuredClone(current);
  broken.results.model_results[0].phase_reached = 'ToDae';
  assert.ok(compareModels(main, broken).losses.some(loss => loss.model === 'Template' && loss.stage === 'Compiled'));
  const swapped = structuredClone(current);
  swapped.results.sim_target_models = ['Template'];
  assert.throws(() => compareModels(main, swapped), /incorrect simulation roster/);
  const fake = structuredClone(current);
  fake.quality.standalone_exclusions.Example = { reason: 'partial' };
  assert.throws(() => compareModels(main, fake), /incorrect standalone exclusions/);
  current.results.model_results[1].sim_status = 'sim_solver_fail';
  assert.ok(compareModels(main, current).losses.some(loss => loss.model === 'Example' && loss.stage === 'Simulated'));
});
