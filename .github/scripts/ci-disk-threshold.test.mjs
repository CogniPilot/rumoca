import assert from 'node:assert/strict';
import { mkdtempSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import test from 'node:test';

const workflow = readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');

function script(name) {
  const start = workflow.indexOf(`      - name: ${name}\n`);
  assert.notEqual(start, -1, name);
  const step = workflow.slice(start, workflow.indexOf('\n      - ', start + 1));
  return step.split('        run: |\n')[1].replace(/^ {10}/gm, '');
}

// Runs a step with `df` reporting `free` for each path, and every command that
// could touch the host replaced by one that only records its call.
function run(name, free, dfStatus = 0) {
  const root = mkdtempSync(join(tmpdir(), 'rumoca-disk-threshold-'));
  const bin = join(root, 'bin');
  mkdirSync(bin);
  const calls = join(root, 'calls');
  const rows = ['Filesystem 1G-blocks Used Available Use% Mounted', ...free.map(value => `/dev/root 145G 61G ${value} 42% /`)];
  writeFileSync(join(root, 'df.txt'), `${rows.join('\n')}\n`);
  writeFileSync(join(bin, 'df'), `#!/usr/bin/env bash\ncat '${root}/df.txt'\nexit ${dfStatus}\n`, { mode: 0o755 });
  for (const command of ['sudo', 'du', 'rm']) {
    writeFileSync(join(bin, command), `#!/usr/bin/env bash\nprintf '%s\\n' "${command} $*" >> '${calls}'\n`, { mode: 0o755 });
  }
  writeFileSync(calls, '');
  const result = spawnSync('bash', ['-c', script(name)], { cwd: root, env: { ...process.env, PATH: `${bin}:${process.env.PATH}` }, encoding: 'utf8', timeout: 5000 });
  assert.ifError(result.error);
  return { status: result.status, output: result.stdout, calls: readFileSync(calls, 'utf8') };
}

const steps = ['Reclaim unused SDKs before Linux tests', 'Reclaim runner disk before coverage'];
for (const name of steps) {
  test(`${name}: the SDKs stay when every path has 40 GB free`, () => {
    for (const free of [['84G', '84G'], ['40G', '40G']]) {
      const result = run(name, free);
      assert.equal(result.status, 0);
      assert.match(result.output, /GB free: nothing to reclaim/);
      assert.doesNotMatch(result.calls, /sudo/);
    }
  });
  test(`${name}: the SDKs go when any path is short of space or cannot be read`, () => {
    for (const free of [['39G', '39G'], ['84G', '14G'], ['14G', '84G'], [], ['-', '84G'], ['84G', '-'], ['84G', '1.2T']]) {
      const result = run(name, free);
      assert.equal(result.status, 0, free.join());
      assert.match(result.calls, /^sudo rm -rf .*\/usr\/local\/lib\/android/m, free.join());
    }
  });
}
test('coverage reclaims when df fails, and always drops the helper build', () => {
  assert.match(run(steps[1], ['84G'], 1).calls, /^sudo rm -rf/m);
  assert.match(run(steps[1], ['84G']).calls, /^rm -rf target\/debug\/deps /m);
});
