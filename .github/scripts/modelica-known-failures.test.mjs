import assert from 'node:assert/strict';
import { copyFileSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import test from 'node:test';

const source = new URL('../../infra/modelica_models/', import.meta.url);

// Runs the real check script in a scratch repository with a stub CLI that
// fails, with the error E1, on every model whose name contains Broken.
function check(checks, known) {
  const repo = mkdtempSync(join(tmpdir(), 'modelica-checks-'));
  try {
    const dir = join(repo, 'infra/modelica_models');
    mkdirSync(dir, { recursive: true });
    copyFileSync(new URL('check_with_rumoca.sh', source), join(dir, 'check_with_rumoca.sh'));
    writeFileSync(join(dir, 'rumoca-checks.txt'), checks);
    writeFileSync(join(dir, 'rumoca-known-failures.txt'), known);
    const cli = join(repo, 'cli');
    writeFileSync(cli, '#!/bin/sh\ncase "$*" in *Broken*) echo "error[E1]: broken"; exit 1 ;; esac\n', { mode: 0o755 });
    const result = spawnSync('bash', [join(dir, 'check_with_rumoca.sh'), cli, repo], { encoding: 'utf8' });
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
