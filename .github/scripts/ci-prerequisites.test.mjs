import { test } from 'node:test';
import assert from 'node:assert/strict';
import { readFileSync, mkdtempSync, writeFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';

const action = readFileSync(new URL('../actions/apt-install/action.yml', import.meta.url), 'utf8');
const script = action.split('      run: |\n')[1].replace(/^        /gm, '');
// The real `sleep`, resolved before `runApt` puts its stand-ins first on PATH.
const realSleep = spawnSync('bash', ['-c', 'command -v sleep'], { encoding: 'utf8' }).stdout.trim();

function runApt(statuses, dnsAttempts = [], command = script) {
  const dir = mkdtempSync(join(tmpdir(), 'rumoca-apt-'));
  try {
    const commands = {
      'dpkg-query': 'exit 1',
      sleep: 'exit 0',
      // Everything but apt-get is accepted, after its input is read: a stand-in
      // that exits first closes the pipe of `printf ... | sudo tee` under the
      // writer, which then dies of SIGPIPE.
      sudo: `case " $* " in
  *" apt-get "*) ;;
  *) cat > /dev/null; exit 0 ;;
esac
printf '%s\\n' "$*" >> "$LOG"
n=$(cat "$COUNT" 2>/dev/null || echo 0)
n=$((n + 1)); echo "$n" > "$COUNT"
status=$(sed -n "\${n}p" "$STATUSES")
case ",${dnsAttempts.join(',')}," in
  *",$n,"*) echo "E: Failed to fetch archive: Temporary failure resolving 'archive.ubuntu.com'" >&2 ;;
esac
exit "\${status:-99}"`,
    };
    for (const [name, body] of Object.entries(commands)) {
      writeFileSync(join(dir, name), '#!/bin/bash\n' + body + '\n', { mode: 0o755 });
    }
    writeFileSync(join(dir, 'statuses'), statuses.join('\n') + '\n');
    const result = spawnSync('bash', ['-c', command], {
      encoding: 'utf8',
      env: { ...process.env, PATH: `${dir}:${process.env.PATH}`, APT_PACKAGES: 'libudev-dev',
        APT_TIMEOUT_SECONDS: '300', LOG: join(dir, 'log'), COUNT: join(dir, 'count'), STATUSES: join(dir, 'statuses') },
    });
    return { ...result, commands: readFileSync(join(dir, 'log'), 'utf8') };
  } finally { rmSync(dir, { recursive: true, force: true }); }
}

test('successful install stops immediately and retains separate network/wall limits', () => {
  const r = runApt([0]);
  assert.equal(r.status, 0);
  assert.equal(r.commands.trim().split('\n').length, 1);
  assert.match(r.commands, /300s apt-get/);
  assert.match(r.commands, /Acquire::http::Timeout=20/);
  assert.match(r.stdout, /stage=install exit=0 elapsed=\d+s/);
});
test('timeout is diagnosed and a successful refresh/install recovers', () => {
  const r = runApt([124, 0, 0]);
  assert.equal(r.status, 0);
  assert.match(r.stdout, /stage=install exit=124/);
  assert.match(r.stdout, /exceeded its wall-clock limit/);
  assert.equal(r.commands.trim().split('\n').length, 3);
});
test('persistent install failure remains fatal after bounded retries', () => {
  const r = runApt([100, 0, 100, 0, 100, 0, 100]);
  assert.equal(r.status, 1);
  assert.equal(r.commands.trim().split('\n').length, 7);
  assert.match(r.stdout, /installation failed after bounded retries/);
});

test('exhausted DNS setup is explicitly marked without changing failure status', () => {
  // Install, two refreshes, the canonical refresh, then three DNS backoff refreshes.
  const r = runApt([100, 100, 100, 100, 100, 100, 100], [1, 2, 3, 4, 5, 6, 7]);
  assert.equal(r.status, 1);
  assert.equal(r.commands.trim().split('\n').length, 7);
  assert.match(r.stdout, /retrying in 30s[\s\S]*retrying in 60s[\s\S]*retrying in 120s/);
  assert.match(r.stdout, /::error title=APT mirror DNS failure::/);
});

test('a DNS outage that clears during backoff installs inside the job', () => {
  // DNS fails through the canonical refresh, then the first backoff refresh
  // and install succeed: no job rerun, no failure marker.
  const r = runApt([100, 100, 100, 100, 0, 0], [1, 2, 3, 4]);
  assert.equal(r.status, 0);
  assert.equal(r.commands.trim().split('\n').length, 6);
  assert.match(r.stdout, /retrying in 30s/);
  assert.doesNotMatch(r.stdout, /::error title=APT mirror DNS failure::/);
});

test('backoff stops once the failure is no longer DNS', () => {
  // The first backoff refresh fails for another reason: no further backoff.
  const r = runApt([100, 100, 100, 100, 100], [1, 2, 3, 4]);
  assert.equal(r.status, 1);
  assert.equal(r.commands.trim().split('\n').length, 5);
  assert.doesNotMatch(r.stdout, /retrying in 60s/);
  assert.doesNotMatch(r.stdout, /::error title=APT mirror DNS failure::/);
});

test('an earlier DNS error cannot mark a later permanent package failure', () => {
  const r = runApt([100, 0, 100, 0, 100, 0, 100], [1]);
  assert.equal(r.status, 1);
  assert.doesNotMatch(r.stdout, /::error title=APT mirror DNS failure::/);
});

test('a write piped through sudo cannot lose a race with the stand-in', () => {
  const piped = `set -euo pipefail\n{ ${realSleep} 0.2; echo mirror; } | sudo tee /dev/null > /dev/null\nsudo apt-get update`;
  assert.equal(runApt([0], [], piped).status, 0);
});

test('recovered DNS setup does not emit a failure marker', () => {
  const r = runApt([100, 0, 0], [1]);
  assert.equal(r.status, 0);
  assert.doesNotMatch(r.stdout, /::error title=APT mirror DNS failure::/);
});

test('the macOS/Windows clippy step runs after setup-python with its interpreter bound', () => {
  const workflow = readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');
  const start = workflow.indexOf('\n  test:\n');
  assert.ok(start >= 0, 'ci.yml has a test job');
  const job = workflow.slice(start);
  const python = job.indexOf('        id: python\n        uses: actions/setup-python@');
  const clippy = job.indexOf('      - name: Clippy with warnings denied (macOS and Windows)');
  assert.ok(python > 0, 'the test job sets up Python with id python');
  assert.ok(clippy > python, 'clippy runs after Python setup');
  const step = job.slice(clippy, job.indexOf('\n      - name:', clippy + 1));
  assert.match(step, /PYO3_PYTHON: \$\{\{ steps\.python\.outputs\.python-path \}\}/);
  assert.match(step, /run: cargo xtask verify clippy/);
});

test('Linux x86_64 Python jobs retry only the Nix archive and require its pinned bytes', () => {
  const workflow = readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');
  const steps = workflow.split('\n  build-python-wheels:\n')[1].split('\n  build-python-sdist:\n')[0]
    .split('\n      - name: ');
  const at = steps.findIndex(step => step.startsWith('Fetch the pinned Linux x86_64 Nix archive\n'));
  assert.ok(at > 0);
  const [fetch, install, verify, other] = steps.slice(at, at + 4);
  for (const step of [fetch, install, verify]) {
    assert.match(step, /^        if: matrix.nix_system == 'x86_64-linux'$/m);
    assert.doesNotMatch(step, /continue-on-error|always\(\)/);
  }
  assert.match(other, /if: runner.os != 'Windows' && matrix.nix_system != 'x86_64-linux'/);
  assert.match(install, /determinate: false/);
  assert.ok(install.includes('nix-package-url: file://${{ runner.temp }}/nix-2.36.1-x86_64-linux.tar.xz'));
  const command = fetch.split('        run: |\n')[1].replace(/^          /gm, '');
  assert.match(command, /--connect-timeout 15 --max-time 90 --retry 3 --retry-max-time 180/);
  assert.doesNotMatch(command, /--retry-all-errors/);
  const dir = mkdtempSync(join(tmpdir(), 'nix-archive-'));
  try {
    // curl owns transient retries. Its final failure must stop the step even
    // when the output file already contains the expected fixture bytes.
    writeFileSync(join(dir, 'curl'), `#!/bin/bash
set -eu
while [[ "$1" != --output ]]; do shift; done
test "$2" = nix-2.36.1-x86_64-linux.tar.xz
test "$3" = "https://releases.nixos.org/nix/nix-2.36.1/$2"
printf abc > "$2"
exit "$TRANSFER_STATUS"
`, { mode: 0o755 });
    const run = (body, status) => spawnSync('bash', ['-c', body], { encoding: 'utf8',
      env: { ...process.env, PATH: `${dir}:${process.env.PATH}`, RUNNER_TEMP: dir, TRANSFER_STATUS: String(status) } });
    assert.notEqual(run(command, 0).status, 0, 'wrong bytes');
    const fixture = command.replace('f2e2db957cdd61d1553e1080e984044413cf46c714ce06ba2e2cc9b84297e678',
      'ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad');
    assert.equal(run(fixture, 0).status, 0);
    for (const status of [22, 28, 60]) assert.equal(run(fixture, status).status, status);
  } finally { rmSync(dir, { recursive: true, force: true }); }
});
