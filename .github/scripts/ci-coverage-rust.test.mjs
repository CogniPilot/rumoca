import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import test from 'node:test';

const ci = readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');
const job = ci.split('\n  coverage-gate:\n')[1].split(/^  [\w-]+:\n/m)[0];
const script = job.split('      - name: Install Rust\n')[1].split('        run: |\n')[1]
  .split(/^(?!          )/m)[0].replace(/^          /gm, '');

function provision(...results) {
  const dir = mkdtempSync(join(tmpdir(), 'coverage-rust-'));
  try {
    const toolchain = 'nightly-2025-01-02';
    writeFileSync(join(dir, 'rust-toolchain.toml'), `[toolchain]\nchannel = "${toolchain}"\n`);
    writeFileSync(join(dir, 'results'), results.join('\n') + '\n');
    const run = spawnSync('bash', ['-euo', 'pipefail', '-c', `
      sleep() { echo "sleep $*" >> calls; }
      rustup() {
        echo "$*" >> calls
        if [[ "$1" == component ]]; then
          [[ "$*" == "component add llvm-tools-preview --toolchain ${toolchain}" ]] || return 98
          [[ "$(head -1 results)" == component-error ]] && return 43
          return 0
        fi
        outcome=$(head -1 results)
        tail -n +2 results > remaining && mv remaining results
        case "$outcome" in
          success) return 0 ;;
          timeout) echo "error: could not download file from 'https://static.rust-lang.org/dist/2025-01-02/channel-rust-nightly.toml'" >&2
                   echo "    3: Connection timed out (os error 110)" >&2 ;;
          checksum) echo "error: checksum failed" >&2 ;;
          other) echo "error: local operation failed: Connection timed out (os error 110)" >&2 ;;
          *) return 99 ;;
        esac
        return 42
      }
      ${script}
    `], { cwd: dir, encoding: 'utf8', timeout: 5000 });
    const calls = readFileSync(join(dir, 'calls'), 'utf8').trim().split('\n');
    const installs = calls.filter(call => call.startsWith('toolchain install '));
    const delays = calls.filter(call => call.startsWith('sleep '));
    assert.deepEqual(delays, ['sleep 5', 'sleep 15'].slice(0, installs.length - 1));
    for (const call of installs) {
      assert.ok(call.split(' ').includes(toolchain), call);
      assert.match(call, /--no-update\b/);
    }
    if (run.status === 0) assert.equal(calls.at(-1), `component add llvm-tools-preview --toolchain ${toolchain}`);
    return { code: run.status, attempts: installs.length, log: run.stderr + run.stdout };
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

test('coverage installs the pinned toolchain once on a healthy runner', () => {
  const r = provision('success');
  assert.equal(r.code, 0, r.log);
  assert.equal(r.attempts, 1);
});

test('coverage recovers from a manifest connection timeout', () => {
  const r = provision('timeout', 'success');
  assert.equal(r.code, 0, r.log);
  assert.equal(r.attempts, 2);
  assert.match(r.log, /Connection timed out/);
});

test('a missing coverage component cannot produce a successful install', () => {
  const r = provision('success', 'component-error');
  assert.equal(r.code, 43, r.log);
  assert.equal(r.attempts, 1);
});

test('persistent download timeouts preserve the final rustup failure', () => {
  const r = provision('timeout', 'timeout', 'timeout', 'success');
  assert.equal(r.code, 42, r.log);
  assert.equal(r.attempts, 3);
});

test('permanent or unrelated errors stop immediately, even after a transient error', () => {
  for (const outcomes of [['checksum'], ['other'], ['timeout', 'checksum']]) {
    const r = provision(...outcomes, 'success');
    assert.equal(r.code, 42, r.log);
    assert.equal(r.attempts, outcomes.length);
  }
});
