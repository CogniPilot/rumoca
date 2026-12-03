import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { mkdtempSync, readFileSync, readdirSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import test from 'node:test';

const repo = fileURLToPath(new URL('../../', import.meta.url));
const ci = readFileSync(join(repo, '.github/workflows/ci.yml'), 'utf8');

test('the release zip holds modelica/ and opens with the vendor-independent line', () => {
  const out = mkdtempSync(join(tmpdir(), 'rml-'));
  try {
    execFileSync(join(repo, 'infra/modelica_models/package_rml.sh'), ['1.2.3', out]);
    assert.deepEqual(readdirSync(out), ['rml-1.2.3.zip']);
    execFileSync('unzip', ['-q', join(out, 'rml-1.2.3.zip'), '-d', out]);
    const library = join(out, 'rml-1.2.3');
    const committed = execFileSync('git', ['ls-tree', '-r', '--name-only', 'HEAD:modelica'],
      { cwd: repo, encoding: 'utf8' }).trim().split('\n').concat(['LICENSE', 'NOTICE']).sort();
    const packaged = readdirSync(library, { recursive: true, withFileTypes: true })
      .filter(entry => !entry.isDirectory())
      .map(entry => join(entry.parentPath, entry.name).slice(library.length + 1)).sort();
    assert.deepEqual(packaged, committed);
    const [title, blank, line] = readFileSync(join(library, 'README.md'), 'utf8').split('\n');
    assert.match(title, /^# RML/);
    assert.equal(blank, '');
    assert.match(line, /^Vendor independent/);
  } finally {
    rmSync(out, { recursive: true, force: true });
  }
});

test('the release attaches the zip, and the library checks run on its contents', () => {
  const deploy = ci.slice(ci.indexOf('\n  deploy:\n'));
  assert.match(deploy, /infra\/modelica_models\/package_rml\.sh "\$\{tag#v\}" release-assets/);
  assert.match(deploy, /--notes "RML, the rumoca Modelica library, is vendor independent/);
  const checks = ci.slice(ci.indexOf('\n  modelica-library:\n'), ci.indexOf('\n  kani:\n'));
  assert.match(checks, /package_rml\.sh check target\/rml\n/);
  assert.match(checks, /ModelicaStandardLibrary-4\.1\.0 target\/rml\/rml-check\n/);
});
