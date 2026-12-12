// The viewer code /sim took from Ocean Web is what viewer-provenance.json
// says: each file it lists is in packages/sim/viewer, with the bytes it had at
// the recorded Ocean Web commit, unless the record names it as edited and why.
// So a change to the imported code is declared, never silent drift.
//
//   node packages/sim/check-viewer-provenance.mjs
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {readFile} from 'node:fs/promises';

const record = JSON.parse(await readFile(new URL('./viewer-provenance.json', import.meta.url), 'utf8'));
const sha256 = bytes => createHash('sha256').update(bytes).digest('hex');
const drifted = [], missing = [];
for (const [path, upstream] of Object.entries(record.files)) {
  const bytes = await readFile(new URL('./viewer/' + path, import.meta.url)).catch(() => null);
  if (!bytes) missing.push(path);
  else if (sha256(bytes) !== upstream && !Object.hasOwn(record.edited, path)) drifted.push(path);
}
for (const [path, why] of Object.entries(record.edited)) {
  assert.ok(Object.hasOwn(record.files, path), path + ' is named as edited but was not imported');
  assert.ok(typeof why === 'string' && why.length > 0, path + ' is named as edited without a reason');
}
assert.deepEqual(missing, [], 'every imported file is in packages/sim/viewer');
assert.deepEqual(drifted, [], 'an imported file differs from Ocean Web ' + record.commit + ' without being named as edited');
console.log('Viewer provenance passed: ' + Object.keys(record.files).length + ' files from Ocean Web ' + record.commit.slice(0, 8)
  + ', ' + Object.keys(record.edited).length + ' named as edited.');
