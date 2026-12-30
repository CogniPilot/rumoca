import assert from 'node:assert/strict';
import fs from 'node:fs';
import path from 'node:path';
import { createHash } from 'node:crypto';
import { execFileSync } from 'node:child_process';

export const ARTIFACT_NAME = 'msl-compatibility-report';
const PAYLOADS = ['msl_quality_current.json', 'msl_results.json'];
const MANIFEST = 'msl_main_snapshot.json';
const SHA = /^[0-9a-f]{40}$/;

// How long the msl-tested-main job waits for tested main's report: main
// publishes it from its msl-merge job, after its shards (60 min) and the merge
// itself (30 min), so the bound covers both and stays inside the lookup job's
// own 100-minute timeout.
export const TESTED_MAIN_WAIT_MS = 95 * 60 * 1000;

export function testedMainSha(sourceSha, parentLine) {
  assert.match(sourceSha, SHA, 'invalid CI source SHA');
  const [commit, first, second, ...extra] = parentLine.trim().split(/\s+/);
  assert.equal(commit, sourceSha, 'checkout does not match CI source');
  assert.match(first ?? '', SHA, 'PR checkout must contain its first parent');
  assert.match(second ?? '', SHA, 'PR checkout must be the test merge, not PR head');
  assert.equal(extra.length, 0, 'expected a two-parent PR test merge');
  return first;
}

// Artifacts are measured history, not the separately promoted quality floor.
// A complete MSL job is usable even if another job in main's CI run failed.
// The PR-vs-main comparison needs the artifact, so a main without one fails.
export async function findMainArtifact(options) {
  const found = await resolveMainArtifact(options);
  if (found.unavailable) throw new Error(found.unavailable);
  return found.artifact;
}

// Tested main's artifact, or why main has none. Exactly one state is a value
// rather than an error: main's CI completed and left no usable MSL snapshot
// (none recorded, or expired). A main still pending past the bounded wait, an
// API failure or an artifact from another source throws.
export async function resolveMainArtifact({ github, repo, sha, timeoutMs = 600000,
  pollMs = 15000, now = Date.now, sleep = ms => new Promise(r => setTimeout(r, ms)),
  log = () => {} }) {
  assert.match(sha, SHA, 'invalid main SHA');
  const deadline = now() + timeoutMs;
  for (;;) {
    const runs = await github.paginate(github.rest.actions.listWorkflowRuns, {
      ...repo, workflow_id: 'ci.yml', head_sha: sha, branch: 'main', event: 'push', per_page: 100,
    });
    const exact = runs.filter(run => run.head_sha === sha && run.head_branch === 'main'
      && run.event === 'push' && run.head_repository?.full_name === repo.owner + '/' + repo.repo);
    const found = await artifactInRuns(github, repo, sha, exact);
    if (found.artifact) return { artifact: found.artifact };
    const pending = exact.some(run => run.status !== 'completed');
    if (exact.length && !pending) {
      return { unavailable: 'main baseline unavailable for ' + sha + ': '
        + (found.expired ? 'artifact expired; rebase onto main' : 'main CI produced no MSL snapshot; rebase onto main') };
    }
    if (now() >= deadline) throw new Error('main baseline pending for ' + sha + ': bounded wait expired');
    log('Waiting for the MSL snapshot of main at ' + sha);
    await sleep(Math.min(pollMs, deadline - now()));
  }
}

async function artifactInRuns(github, repo, sha, runs) {
  let expired = false;
  for (const run of runs) {
    const artifacts = await github.paginate(github.rest.actions.listWorkflowRunArtifacts, {
      ...repo, run_id: run.id, per_page: 100,
    });
    const matches = artifacts.filter(a => a.name === ARTIFACT_NAME);
    expired ||= matches.some(a => a.expired);
    const artifact = matches.find(a => !a.expired);
    if (!artifact) continue;
    assert.ok(!artifact.workflow_run || artifact.workflow_run.head_sha === sha,
      'artifact workflow source differs from requested main');
    return { artifact: { sha, runId: run.id, artifactId: artifact.id }, expired };
  }
  return { expired };
}

// Tested main's report, downloaded by the exact artifact ID the lookup bound.
// download-artifact lists only the latest artifact of each name, so a rerun of
// main that uploads a newer report of the same name would hide the bound one;
// the REST artifact endpoints address it by ID alone. The artifact must be the
// report of the bound run and main SHA, and the bytes must match its digest.
export async function downloadMainArtifact({ github, repo, binding, dir }) {
  assert.match(binding.sha, SHA, 'invalid main SHA');
  const artifactId = Number(binding.artifactId), runId = Number(binding.runId);
  assert.ok(Number.isSafeInteger(artifactId) && artifactId > 0, 'invalid main artifact ID');
  assert.ok(Number.isSafeInteger(runId) && runId > 0, 'invalid main run ID');
  const { data: artifact } = await github.rest.actions.getArtifact({ ...repo, artifact_id: artifactId });
  assert.equal(artifact.id, artifactId, 'artifact ID differs from the bound report');
  assert.equal(artifact.name, ARTIFACT_NAME, 'bound artifact is not the MSL report');
  assert.equal(artifact.expired, false, 'bound main artifact expired; rebase onto main');
  assert.equal(artifact.workflow_run?.id, runId, 'artifact run differs from the bound main run');
  assert.equal(artifact.workflow_run?.head_sha, binding.sha, 'artifact workflow source differs from requested main');
  assert.match(artifact.digest ?? '', /^sha256:[0-9a-f]{64}$/, 'bound artifact has no sha256 digest');
  const { data } = await github.rest.actions.downloadArtifact({
    ...repo, artifact_id: artifactId, archive_format: 'zip',
  });
  const zip = Buffer.from(data);
  assert.equal('sha256:' + createHash('sha256').update(zip).digest('hex'), artifact.digest,
    'downloaded artifact differs from its digest');
  fs.mkdirSync(dir, { recursive: true });
  const archive = path.join(dir, '.msl-main-artifact.zip');
  fs.writeFileSync(archive, zip);
  try {
    execFileSync('unzip', ['-q', '-o', archive, '-d', dir], { stdio: ['ignore', 'ignore', 'pipe'] });
  } finally {
    fs.rmSync(archive, { force: true });
  }
  return { sha: binding.sha, runId, artifactId };
}

function readJson(dir, name) {
  return JSON.parse(fs.readFileSync(path.join(dir, name), 'utf8'));
}

function digest(dir, name) {
  return createHash('sha256').update(fs.readFileSync(path.join(dir, name))).digest('hex');
}

export function readFullSnapshot(dir, sha) {
  assert.match(sha, SHA, 'invalid snapshot source SHA');
  const quality = readJson(dir, PAYLOADS[0]);
  const results = readJson(dir, PAYLOADS[1]);
  assert.equal(quality.git_commit, sha, 'quality snapshot is not the requested commit');
  assert.equal(results.git_commit, sha, 'model results are not the requested commit');
  assert.equal(quality.run_scope, 'full', 'main baseline must be a full MSL run');
  assert.ok(quality.partial === undefined || quality.partial === false, 'partial MSL snapshot');
  assert.equal(quality.parity_measured, true, 'MSL parity unmeasured');
  assert.equal(results.msl_version, quality.msl_version, 'MSL versions differ within snapshot');
  assert.ok(typeof quality.msl_version === 'string' && quality.msl_version.length > 0, 'missing MSL version');
  assert.ok(typeof quality.omc_version === 'string' && quality.omc_version.length > 0, 'missing OMC version');
  assert.ok(Number.isInteger(quality.quality_gate_version), 'missing quality schema');
  assert.ok(Number.isInteger(quality.sim_target_models) && quality.sim_target_models > 0, 'missing simulation target count');
  modelMap(results);
  return { quality, results };
}

export function recordMainSnapshot(dir, sha, runId) {
  readFullSnapshot(dir, sha);
  assert.ok(Number.isSafeInteger(Number(runId)) && Number(runId) > 0, 'invalid main run ID');
  const manifest = { version: 1, sha, runId: Number(runId),
    payloads: Object.fromEntries(PAYLOADS.map(name => [name, digest(dir, name)])) };
  fs.writeFileSync(path.join(dir, MANIFEST), JSON.stringify(manifest, null, 2) + '\n');
  return manifest;
}

export function readMainBaseline(dir, binding) {
  const snapshot = readFullSnapshot(dir, binding.sha);
  // The already-published artifact of the exact pre-cutover main bootstraps
  // this change. Its Actions run AND both embedded commits bind the source;
  // no checked-in file or another run's SHA is a substitute.
  const manifestPath = path.join(dir, MANIFEST);
  let provenance = 'Actions push/main run and both embedded source commits';
  if (fs.existsSync(manifestPath)) {
    const manifest = readJson(dir, MANIFEST);
    assert.equal(manifest.version, 1, 'unsupported main snapshot manifest');
    assert.equal(manifest.sha, binding.sha, 'manifest main SHA differs');
    assert.equal(manifest.runId, Number(binding.runId), 'manifest run differs');
    assert.deepEqual(Object.keys(manifest.payloads).sort(), [...PAYLOADS].sort(), 'manifest payload set differs');
    for (const name of PAYLOADS) assert.equal(manifest.payloads[name], digest(dir, name), 'snapshot payload hash differs');
    provenance += ' plus payload-hash manifest';
  }
  return { ...snapshot, provenance };
}

function modelMap(results) {
  assert.ok(Array.isArray(results.model_results) && results.model_results.length > 0, 'missing per-model results');
  const map = new Map();
  for (const row of results.model_results) {
    assert.ok(typeof row.model_name === 'string' && row.model_name.length > 0, 'invalid model identity');
    assert.ok(!map.has(row.model_name), 'duplicate model identity: ' + row.model_name);
    assert.ok(typeof row.phase_reached === 'string' && row.phase_reached.length > 0, 'missing model phase');
    for (const key of ['is_partial', 'is_balanced', 'initial_balance_ok']) {
      assert.ok(row[key] == null || typeof row[key] === 'boolean', 'invalid model boolean: ' + key);
    }
    map.set(row.model_name, row);
  }
  return map;
}

// Match balance_pipeline_reporting.rs and process_success_result's balance
// cohort: only successfully compiled, non-partial classes count as balanced.
// Simulation completion is never a claim of trace parity/certification.
function stages(row, simulationTarget = true) {
  const phase = row.phase_reached;
  const balanceEligible = phase === 'Success' && row.is_partial !== true;
  const solve = simulationTarget && (row.ir_solve_file != null || row.ir_solve_seconds != null
    || ['SimBuild', 'IC', 'Sim'].includes(row.timeout_phase));
  const ic = solve && (row.ic_status === 'ic_ok' || row.timeout_phase === 'Sim');
  return { Flattened: ['ToDae', 'Success'].includes(phase), Compiled: phase === 'Success',
    Balanced: balanceEligible && row.is_balanced === true,
    'Initial balance': balanceEligible && row.initial_balance_ok === true,
    'IR-Solve': solve, 'IC solved': ic, Simulated: ic && row.sim_status === 'sim_ok' };
}

// The standing list of reviewed stage drops: the one home of that fact, which
// the per-model gate and the promotion ratchet read too
// (rumoca_msl_quality::stage_drops). Its Rust parser, run by the tests on every
// PR, also enforces the cause rules (a legitimate cause is one of two; no
// internal ids).
export const STAGE_DROPS_FILE = 'crates/rumoca-test-msl/tests/msl_tests/msl_reviewed_stage_drops.json';
// The stages of stages() a final watchdog kill in each reviewable phase costs.
// No other loss is ever excused.
const KILL_LOSSES = { Solve: ['IR-Solve', 'IC solved', 'Simulated'], SimBuild: ['IC solved', 'Simulated'],
  IC: ['IC solved', 'Simulated'], Sim: ['Simulated'] };

// Read the standing list under root, or none when the file is absent (a tree
// without it accepts no stage drop). Refuses another schema, an unknown field,
// a stage that is not reviewable and an entry without a cause.
export function readReviewedStageDrops(root = process.cwd()) {
  const file = path.join(root, STAGE_DROPS_FILE);
  if (!fs.existsSync(file)) return {};
  const list = JSON.parse(fs.readFileSync(file, 'utf8'));
  assert.deepEqual(Object.keys(list).sort(), ['schema_version', 'stage_drops'], STAGE_DROPS_FILE + ': unexpected fields');
  assert.equal(list.schema_version, 1, STAGE_DROPS_FILE + ': unsupported schema');
  for (const [model, entry] of Object.entries(list.stage_drops)) {
    // runner_class (optional, Sim only) tells the Rust gate's stale rule that
    // the outcome depends on the runner's CPU class; this check does not use it.
    const { runner_class: runnerClass, ...required } = entry;
    assert.deepEqual(Object.keys(required).sort(), ['cause', 'phase'], STAGE_DROPS_FILE + ': ' + model + ': unexpected fields');
    assert.ok(runnerClass === undefined || (typeof runnerClass === 'boolean' && (!runnerClass || entry.phase === 'Sim')),
      STAGE_DROPS_FILE + ': ' + model + ': runner_class is a boolean of a Sim entry');
    assert.ok(Object.hasOwn(KILL_LOSSES, entry.phase), STAGE_DROPS_FILE + ': ' + model + ': stage is not reviewable');
    assert.ok(typeof entry.cause === 'string' && entry.cause.trim(), STAGE_DROPS_FILE + ': ' + model + ': no cause');
  }
  return list.stage_drops;
}

// Whether a reviewed stage drop excuses losing `stage`: the model has an entry,
// its current row is a watchdog kill in the entry's stage, and the kill costs
// `stage`. Results are uploaded only after each kill was re-measured, so a
// kill here is final.
function excused(stageDrops, model, row, stage) {
  const entry = Object.hasOwn(stageDrops, model) ? stageDrops[model] : undefined;
  return entry !== undefined && row?.timeout_phase === entry.phase && KILL_LOSSES[entry.phase].includes(stage);
}

// Check the recorded partition against the same source evidence as the Rust
// selector. Previous main artifacts sent the entire compiler census to OMC.
function standaloneRoster({ quality, results }, classes) {
  const source = new URL('../../crates/rumoca-msl-quality/msl_component_examples.json', import.meta.url);
  const manifest = JSON.parse(fs.readFileSync(source, 'utf8'));
  const reviewed = new Map(manifest.msl_version === quality.msl_version
    ? manifest.components.map(entry => [entry.model, entry]) : []);
  const excluded = {}, targets = new Set();
  for (const [name, row] of classes) {
    if (row.is_partial === true) excluded[name] = { reason: 'partial' };
    else if (reviewed.has(name)) {
      const { requires, example } = reviewed.get(name);
      excluded[name] = { reason: 'requires_enclosing_model', requires, example };
    } else {
      targets.add(name);
      continue;
    }
    assert.notEqual(row.sim_status, 'sim_ok', 'compiler-only class completed simulation: ' + name);
  }
  const legacy = quality.standalone_exclusions === undefined;
  if (!legacy) assert.deepEqual(quality.standalone_exclusions, excluded, 'incorrect standalone exclusions');
  const recorded = results.sim_target_models;
  assert.ok(Array.isArray(recorded) && recorded.length === quality.sim_target_models,
    'incomparable main baseline context: sim_target_models');
  const expected = legacy ? new Set(classes.keys()) : targets;
  assert.equal(recorded.length, expected.size, 'incomplete simulation roster');
  assert.deepEqual(new Set(recorded), expected, 'incorrect simulation roster');
  return targets;
}

function comparisonTargets(baseline, current, previous, next) {
  if (current.quality.standalone_exclusions === undefined) {
    assert.equal(baseline.quality.standalone_exclusions, undefined, 'missing standalone roster evidence');
    assert.equal(current.quality.sim_target_models, baseline.quality.sim_target_models,
      'incomparable main baseline context: sim_target_models');
    return null;
  }
  const targets = standaloneRoster(current, next);
  assert.deepEqual(standaloneRoster(baseline, previous), targets, 'standalone targets changed');
  return targets;
}

// A change that raises the quality gate version is still compared model by
// model: the stage memberships read only each model's own outcome (phase,
// balance, initial conditions, sim_status), which no gate version changes. The
// raised version is reported. A gate version below main's, or a different
// library, reference or target set, cannot be compared.
export function compareModels(baseline, current, stageDrops = {}) {
  const previous = modelMap(baseline.results), next = modelMap(current.results);
  for (const key of ['msl_version', 'omc_version']) {
    assert.deepEqual(current.quality[key], baseline.quality[key], 'incomparable main baseline context: ' + key);
  }
  const targets = comparisonTargets(baseline, current, previous, next);
  const measuredStages = row => stages(row, !targets || targets.has(row.model_name));
  const mainVersion = baseline.quality.quality_gate_version, version = current.quality.quality_gate_version;
  assert.ok(Number.isInteger(version) && version >= mainVersion,
    'incomparable main baseline context: quality_gate_version ' + version + ' is below main\'s ' + mainVersion);
  const losses = [], reviewed = [], counts = {};
  for (const stage of Object.keys(stages(previous.values().next().value))) counts[stage] = { main: 0, current: 0 };
  for (const row of next.values()) for (const [stage, ok] of Object.entries(measuredStages(row))) counts[stage].current += Number(ok);
  for (const [model, row] of previous) {
    const after = next.has(model) ? measuredStages(next.get(model)) : {};
    for (const [stage, ok] of Object.entries(measuredStages(row))) {
      counts[stage].main += Number(ok);
      if (!ok || after[stage]) continue;
      const loss = { model, stage,
        status: next.get(model)?.sim_status ?? next.get(model)?.phase_reached ?? 'missing-result' };
      if (excused(stageDrops, model, next.get(model), stage)) reviewed.push({ ...loss, cause: stageDrops[model].cause });
      else losses.push(loss);
    }
  }
  const comparison = { counts, losses, reviewed };
  if (version > mainVersion) comparison.gateVersionRaised = { main: mainVersion, current: version };
  return comparison;
}

function code(value) {
  return '`' + String(value).replaceAll('`', '&#96;').replaceAll('|', '\\|')
    .replace(/[\r\n]/g, ' ').replaceAll('@', '@\u200b') + '`';
}

export function renderMainComparison(binding, comparison, provenance) {
  const lines = ['**vs main at ' + code(binding.sha) + '**', '',
    'Main snapshot: Actions run ' + binding.runId + ', artifact ' + binding.artifactId + '.',
    'Source binding: ' + provenance + '.', '',
    ...(comparison.gateVersionRaised ? ['**This change raises the quality gate from v' + comparison.gateVersionRaised.main
      + ' to v' + comparison.gateVersionRaised.current + '.** Model/stage memberships are compared below; '
      + 'the quality numbers follow the new version\'s rules.', ''] : []),
    comparison.losses.length ? '**🔴 Model regression: ' + comparison.losses.length + ' successful model/stage memberships lost.**'
      : '**No previously successful model/stage membership lost.**', '',
    '| Stage | Main | PR test merge | Δ |', '|---|---:|---:|---:|'];
  for (const [stage, counts] of Object.entries(comparison.counts)) {
    const delta = counts.current - counts.main;
    lines.push('| ' + stage + ' | ' + counts.main + ' | ' + counts.current + ' | ' + (delta > 0 ? '+' : '') + delta + ' |');
  }
  if (comparison.losses.length) {
    lines.push('', '| Lost model | Stage | Current status |', '|---|---|---|');
    for (const loss of comparison.losses.slice(0, 20)) lines.push('| ' + code(loss.model) + ' | ' + loss.stage + ' | ' + code(loss.status) + ' |');
    lines.push('', 'Every loss is recorded in msl_main_comparison.json in the current run artifact. Gains never offset losses.');
  }
  if (comparison.reviewed?.length) {
    lines.push('', 'Accepted by the reviewed stage-drop list (' + code(STAGE_DROPS_FILE) + '):', '',
      '| Model | Stage | Current status | Cause |', '|---|---|---|---|');
    for (const loss of comparison.reviewed) {
      lines.push('| ' + code(loss.model) + ' | ' + loss.stage + ' | ' + code(loss.status) + ' | ' + code(loss.cause) + ' |');
    }
  }
  lines.push('', 'Simulated means execution completed, not trace parity. The promoted quality-floor gate is separate.', '');
  return lines.join('\n');
}

export function compareAndAnnotate({ baselineDir, resultsDir, binding, currentSha, root = process.cwd() }) {
  const baseline = readMainBaseline(baselineDir, binding);
  const current = readFullSnapshot(resultsDir, currentSha);
  const comparison = compareModels(baseline, current, readReviewedStageDrops(root));
  return writeComparison(resultsDir, binding, comparison, baseline.provenance);
}

export function writeComparison(resultsDir, binding, comparison, provenance) {
  fs.writeFileSync(path.join(resultsDir, 'msl_main_comparison.json'), JSON.stringify({ binding, ...comparison }, null, 2) + '\n');
  const file = path.join(resultsDir, 'msl_pr_comment.md');
  const marker = '<!-- rumoca-msl-quality-summary -->';
  const body = fs.readFileSync(file, 'utf8');
  assert.ok(body.startsWith(marker), 'missing PR comment marker');
  const note = renderMainComparison(binding, comparison, provenance);
  fs.writeFileSync(file, marker + '\n' + note + '\n' + body.slice(marker.length).trimStart());
  return comparison;
}

export function writeBaselineFailure(resultsDir, message, sha = 'unresolved') {
  fs.mkdirSync(resultsDir, { recursive: true });
  fs.writeFileSync(path.join(resultsDir, 'msl_pr_comment.md'), [
    '<!-- rumoca-msl-quality-summary -->', '### MSL main comparison unavailable', '',
    '**🔴 No PR-vs-main deltas are reported.**', '', 'Tested main: ' + code(sha) + '.', '',
    code(message), '', 'No checked-in or different-commit baseline was substituted.', '',
  ].join('\n'));
}
