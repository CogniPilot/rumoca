import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { spawnSync } from 'node:child_process';
import test from 'node:test';

const script = new URL('./record-runner-cpu.sh', import.meta.url).pathname;
const workflow = readFileSync(new URL('../workflows/ci.yml', import.meta.url), 'utf8');

function record(cpuinfo) {
  const dir = mkdtempSync(join(tmpdir(), 'runner-cpu-'));
  try {
    const file = join(dir, 'cpuinfo');
    writeFileSync(file, cpuinfo);
    const result = spawnSync('bash', [script, file], { encoding: 'utf8' });
    return { status: result.status, text: result.stdout + result.stderr };
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

function cpu(index, model, flags) {
  return `processor\t: ${index}\nmodel name\t: ${model}\nflags\t\t: ${flags}\n\n`;
}

test('a CPU with avx512f is recorded with its model and logical CPU count', () => {
  const xeon = 'Intel(R) Xeon(R) Platinum 8370C CPU @ 2.80GHz';
  const { status, text } = record([0, 1, 2, 3].map(i => cpu(i, xeon, 'fpu sse2 avx2 avx512f avx512dq')).join(''));
  assert.equal(status, 0, text);
  assert.equal(text, `runner cpu: ${xeon} | logical CPUs 4 | avx512f yes\n`);
});
test('a CPU without avx512f says so, and a flag that only contains the name does not count', () => {
  const epyc = 'AMD EPYC 7763 64-Core Processor';
  const { status, text } = record([0, 1].map(i => cpu(i, epyc, 'fpu sse2 avx2 avx512f_like')).join(''));
  assert.equal(status, 0, text);
  assert.equal(text, `runner cpu: ${epyc} | logical CPUs 2 | avx512f no\n`);
});
test('a cpuinfo without a model name is recorded as unknown, not refused', () => {
  const { status, text } = record('processor\t: 0\nflags\t\t: fpu\n');
  assert.equal(status, 0, text);
  assert.equal(text, 'runner cpu: unknown | logical CPUs 1 | avx512f no\n');
});
test('every job whose time or memory is judged records the CPU right after its checkout check', () => {
  for (const job of ['modelica-library', 'kani', 'msl-shards']) {
    const start = workflow.indexOf(`\n  ${job}:\n`);
    assert.notEqual(start, -1, job);
    const end = workflow.slice(start + 1).search(/\n  [a-z][a-z0-9-]*:\n/);
    const body = workflow.slice(start, end === -1 ? undefined : start + 1 + end);
    const steps = [...body.matchAll(/\n {6}- (?:name: ([^\n]+)|uses: ([^\n]+))/g)].map(m => m[1] ?? m[2]);
    const verify = steps.indexOf('Verify source checkout identity');
    assert.notEqual(verify, -1, job);
    assert.equal(steps[verify + 1], 'Record the runner CPU', job);
    assert.match(body, /- name: Record the runner CPU\n {8}run: bash \.github\/scripts\/record-runner-cpu\.sh\n/, job);
  }
});
