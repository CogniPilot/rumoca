import assert from 'node:assert/strict';
import {mkdtempSync, renameSync, rmSync, writeFileSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {join} from 'node:path';

// Separate work directories keep the scenario, diagnostics and child processes isolated.
export async function checkSessions(sites, {jobs = 1, report}, execute) {
  const workers = Number(jobs);
  assert(Number.isSafeInteger(workers) && workers > 0, 'Expected a positive number of jobs');
  assert(sites.length, 'No matching placements');
  const results = new Array(sites.length);
  function checkpoint() {
    if (!report) return;
    const entries = results.filter(Boolean);
    const pending = sites.length - entries.length;
    const temp = report + '.' + process.pid + '.part';
    writeFileSync(temp, JSON.stringify({schema:1, pending, entries}, null, 2)+'\n');
    renameSync(temp,report);
  }
  let next = 0;
  async function run() {
    const directory = mkdtempSync(join(tmpdir(),'rumoca-check-session-'));
    try {
      while (next < sites.length) {
        const slot = next++;
        const {name, test, ...row} = sites[slot];
        try {
          Object.assign(row, await execute(test,directory));
        } catch (error) {
          const message = typeof error === 'string' ? error : error?.message;
          row.error = message || 'Session failed without a message';
        }
        results[slot] = row;
        checkpoint();
        console.log(name, row.error ?? 'stepped');
      }
    } finally {
      rmSync(directory,{recursive:true,force:true});
    }
  }
  checkpoint();
  await Promise.all(Array.from({length:Math.min(workers,sites.length)}, run));
  const failures = results.filter(row => Object.hasOwn(row, 'error'));
  console.log(results.length + ' sessions, ' + failures.length + ' failed');
  assert.equal(failures.length, 0);
}
