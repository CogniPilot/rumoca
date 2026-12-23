import assert from 'node:assert/strict';
import { copyFileSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import test from 'node:test';

const source = new URL('../../infra/modelica_models/', import.meta.url);

// Runs the real check script in a scratch repository with a stub CLI that
// fails, with the error E1, on every model whose name contains Broken, and
// never finishes on one whose name contains Slow, and is killed (as by the
// out-of-memory killer) on one whose name contains Killed.
function check(checks, known, env = {}) {
  const repo = mkdtempSync(join(tmpdir(), 'modelica-checks-'));
  try {
    const dir = join(repo, 'infra/modelica_models');
    mkdirSync(dir, { recursive: true });
    copyFileSync(new URL('check_with_rumoca.sh', source), join(dir, 'check_with_rumoca.sh'));
    writeFileSync(join(dir, 'rumoca-checks.txt'), checks);
    writeFileSync(join(dir, 'rumoca-known-failures.txt'), known);
    // This suite exercises check classification with a stub compiler.
    const library = join(repo, 'library');
    mkdirSync(library);
    const cli = join(repo, 'cli');
    writeFileSync(cli, '#!/bin/sh\ncase "$*" in *Broken*) echo "error[E1]: broken"; exit 1 ;; *Slow*) exec sleep 60 ;; *Killed*) kill -9 $$ ;; esac\n', { mode: 0o755 });
    const result = spawnSync('bash', [join(dir, 'check_with_rumoca.sh'), cli, repo, library], { encoding: 'utf8', env: { ...process.env, ...env } });
    return { status: result.status, text: result.stdout + result.stderr };
  } finally {
    rmSync(repo, { recursive: true, force: true });
  }
}

test('a model that fails as listed does not fail the check', () => {
  const { status, text } = check('dae Good -\ndae Broken -\n', 'dae|Broken|E1|a reason\n');
  assert.equal(status, 0, text);
  assert.match(text, /ok   dae Good/);
  assert.match(text, /known dae Broken/);
});
test('a listed model that passes fails the check', () => {
  const { status, text } = check('dae Good -\n', 'dae|Good|E1|a reason\n');
  assert.equal(status, 1, text);
  assert.match(text, /Good passes but is listed as a known failure/);
});
test('an unlisted model that fails fails the check', () => {
  const { status, text } = check('dae Broken -\n', '');
  assert.equal(status, 1, text);
  assert.match(text, /FAIL dae Broken/);
});
test('a listed model that fails another way fails the check', () => {
  const { status, text } = check('dae Broken -\n', 'dae|Broken|E2|a reason\n');
  assert.equal(status, 1, text);
  assert.match(text, /FAIL dae Broken/);
});
test('a listed model that is not checked fails the check', () => {
  const { status, text } = check('dae Good -\n', 'dae|Gone|E1|a reason\n');
  assert.equal(status, 1, text);
  assert.match(text, /dae Gone is listed as a known failure but is not checked/);
});
test('every listed failure names a checked model and gives its reason', () => {
  const checks = readFileSync(new URL('rumoca-checks.txt', source), 'utf8');
  const known = readFileSync(new URL('rumoca-known-failures.txt', source), 'utf8');
  const rows = known.split('\n').filter(line => line && !line.startsWith('#'));
  for (const row of rows) {
    const [kind, model, expected, reason] = row.split('|');
    assert.ok(checks.includes(`${kind} ${model} `), row);
    assert.ok(expected && reason, row);
  }
});
test('a check past the time cap fails by name', () => {
  const started = Date.now();
  const { status, text } = check('dae Slow -\ndae Good -\n', '', { RUMOCA_CHECK_SECONDS: '1' });
  assert.equal(status, 1, text);
  assert.match(text, /FAIL dae Slow timed out after 1 s/);
  assert.match(text, /ok   dae Good/);
  assert.ok(Date.now() - started < 20_000, 'the cap stopped the stuck check');
});
test('a listed check that times out is known by its timeout', () => {
  const { status, text } = check('dae Slow -\n', 'dae|Slow|timed out after|never finishes (#1)\n', { RUMOCA_CHECK_SECONDS: '1' });
  assert.equal(status, 0, text);
  assert.match(text, /known dae Slow \(timed out after\)/);
});
test('a check killed before the cap is not called a timeout', () => {
  const { status, text } = check('dae Killed -\n', 'dae|Killed|timed out after|never finishes (#1)\n', { RUMOCA_CHECK_SECONDS: '30' });
  assert.equal(status, 1, text);
  assert.match(text, /FAIL dae Killed\n/);
  assert.doesNotMatch(text, /timed out/);
});
