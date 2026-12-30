// The viewer code /sim took from Ocean Web is what viewer-provenance.json
// says: each file it lists is in packages/lab/viewer, with the bytes it had at
// the recorded Ocean Web commit, unless the record names it as edited and why.
// So a change to the imported code is declared, never silent drift.
//
//   node packages/lab/check-viewer-provenance.mjs
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {readFile,readdir} from 'node:fs/promises';

const record = JSON.parse(await readFile(new URL('./viewer-provenance.json', import.meta.url), 'utf8'));
const sha256 = bytes => createHash('sha256').update(bytes).digest('hex');
const shader = /(?:\bvoid\s+main\s*\(|\b(?:float|int|vec[234]|mat[234]|fn)\s+\w+\s*(?:[=(;,:])|\bgl_(?:Position|FragColor|FragCoord|PointSize)\b|@(?:fragment|vertex|compute|group)\b|\bShaderChunk(?:\.\w+|\[[^\]]+\])\s*(?:[+]?=|\.replace\s*\()|#include\s*<|(?:vertexShader|fragmentShader)\s*\.replace\s*\()/;
export function checkViewerProgram(name, bytes) {
  assert.ok(!shader.test(bytes.toString('utf8')),
    name+' contains a local shader. Author effects in Modelica and generate stage bindings.');
}

// These standalone entry points serve the training viewer as well as Lab.
// The code generator checks their contents and rejects tracked copies.
const projections=new Set(['agibot-visor.mjs','level-of-detail.mjs','carry/replay-audio.mjs']);
for(const directory of ['viewer','authoring','preview','carry-lab','training']){
  const root=new URL('./'+directory+'/',import.meta.url);
  for(const file of await readdir(root,{recursive:true})){
    const name=file.replaceAll('\\','/');
    if(!/\.[mc]?[jt]sx?$/i.test(name)||name.split('/').includes('node_modules'))continue;
    if(directory==='viewer'&&(projections.has(name)||/^(generated|vendor)\//.test(name)))continue;
    checkViewerProgram(directory+'/'+name,await readFile(new URL(name,root)));
  }
}

const drifted = [], missing = [];
for (const path of Object.keys(record.contactData)) {
  assert.equal(Object.hasOwn(record.files, path), false);
  await assert.rejects(readFile(new URL('./viewer/' + path, import.meta.url)), {code:'ENOENT'});
}
for (const [path, upstream] of Object.entries(record.files)) {
  const source = path === 'index.html' ? './gui-ocean.html.jinja' : './viewer/' + path;
  const bytes = await readFile(new URL(source, import.meta.url)).catch(() => null);
  if (!bytes) missing.push(path);
  else if (sha256(bytes) !== upstream && !Object.hasOwn(record.edited, path)) drifted.push(path);
}
for (const [path, why] of Object.entries(record.edited)) {
  assert.ok(Object.hasOwn(record.files, path), path + ' is named as edited but was not imported');
  assert.ok(typeof why === 'string' && why.length > 0, path + ' is named as edited without a reason');
}
assert.deepEqual(missing, [], 'every imported file is in packages/lab/viewer');
assert.deepEqual(drifted, [], 'an imported file differs from Ocean Web ' + record.commit + ' without being named as edited');
console.log('Viewer provenance passed: ' + Object.keys(record.files).length + ' files from Ocean Web ' + record.commit.slice(0, 8)
  + ', ' + Object.keys(record.edited).length + ' named as edited.');
