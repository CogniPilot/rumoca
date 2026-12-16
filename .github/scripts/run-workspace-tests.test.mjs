import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import test from 'node:test';

const runner = fileURLToPath(new URL('run-workspace-tests.sh', import.meta.url));

function run(t, output, status) {
  const dir = mkdtempSync(join(tmpdir(), 'workspace-tests-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const summary = join(dir, 'summary.md');
  writeFileSync(summary, '');
  const result = spawnSync('bash', [runner, 'bash', '-c', 'cat; exit "$1"', '--', String(status)], {
    input: output,
    encoding: 'utf8',
    env: { ...process.env, GITHUB_STEP_SUMMARY: summary },
  });
  assert.ifError(result.error);
  assert.equal(result.status, status, result.stderr);
  assert.equal(result.stdout, output);
  return readFileSync(summary, 'utf8');
}

test('names failed nextest tests once and leaves their complete output in the log', t => {
  const failedTest = 'rumoca-tool-lsp server::tests::workshop_codegen_tests::editor_export';
  const output = [
    `        FAIL [   0.616s] (15029/15615) ${failedTest}`,
    '    test server::tests::workshop_codegen_tests::editor_export ... FAILED',
    '    empty artifact FmiTensorDecay/terminalsAndIcons/terminalsAndIcons.xml',
    '        PASS [   0.016s] (15030/15615) rumoca-sim unrelated_test',
    '     Summary [ 539.529s] 15032/15615 tests run: 15031 passed (7 slow), 1 failed, 2 skipped',
    `        FAIL [   0.616s] (15029/15615) ${failedTest}`,
    '',
  ].join('\n');
  const summary = run(t, output, 100);
  assert.equal(summary.split(failedTest).length, 2);
  assert.match(summary, /15032\/15615 tests run/);
  assert.doesNotMatch(summary, /unrelated_test|empty artifact/);
});

test('names failed doctests and reports a build error before test execution', t => {
  const summary = run(t, 'test src/lib.rs - Example (line 9) ... FAILED\r\n', 101);
  assert.match(summary, /test src\/lib\.rs - Example \(line 9\) \.\.\. FAILED\n/);
  assert.match(run(t, 'error[E0308]: mismatched types\n', 101), /mismatched types/);
  assert.match(run(t, 'Terminated\n', 143), /No failed test name was recorded/);
});

test('leaves the summary empty when workspace tests pass', t => {
  assert.equal(run(t, 'test result: ok. 1 passed\n', 0), '');
});
