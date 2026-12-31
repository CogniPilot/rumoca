import assert from 'node:assert/strict';
import {mkdtemp, mkdir, readFile, rm, writeFile} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import path from 'node:path';
import test from 'node:test';
import {JCO_TRANSPILE_VERSION, librarySourceDigest, provenance, requireBuiltFrom} from '../runtime-provenance.mjs';

const commit = 'a'.repeat(40), other = 'b'.repeat(40);

test('the library digest covers Modelica sources and MAT data by path and bytes', async () => {
  const root = await mkdtemp(path.join(tmpdir(), 'rumoca-provenance-'));
  await mkdir(path.join(root, 'Rumoca', 'Worlds'), {recursive: true});
  await writeFile(path.join(root, 'Rumoca', 'package.mo'), 'package Rumoca end Rumoca;\n');
  await writeFile(path.join(root, 'Rumoca', 'Worlds', 'package.mo'), 'within Rumoca; package Worlds end Worlds;\n');
  const first = await librarySourceDigest(root);
  // A file that is not Modelica source does not change it.
  await writeFile(path.join(root, 'Rumoca', 'Worlds', 'thumbnail.png'), 'png');
  assert.equal(await librarySourceDigest(root), first);
  // The compiler folds the actual MAT data into the prepared session.
  const weights = path.join(root, 'Rumoca', 'Weights.mat');
  await writeFile(weights, Buffer.from([0, 1, 0]));
  const trained = await librarySourceDigest(root);
  assert.notEqual(trained, first);
  await writeFile(weights, Buffer.from([0, 2, 0]));
  assert.notEqual(await librarySourceDigest(root), trained);
  await rm(weights);
  assert.equal(await librarySourceDigest(root), first);
  // A changed byte in any .mo file does.
  await writeFile(path.join(root, 'Rumoca', 'Worlds', 'package.mo'), 'within Rumoca; package Worlds end Worlds; \n');
  const edited = await librarySourceDigest(root);
  assert.notEqual(edited, first);
  // So does the same bytes under another path.
  await mkdir(path.join(root, 'Rumoca', 'Moved'));
  await writeFile(path.join(root, 'Rumoca', 'Moved', 'package.mo'), 'within Rumoca; package Worlds end Worlds; \n');
  await rm(path.join(root, 'Rumoca', 'Worlds', 'package.mo'));
  assert.notEqual(await librarySourceDigest(root), edited);
  await rm(root, {recursive: true, force: true});
  const empty = await mkdtemp(path.join(tmpdir(), 'rumoca-provenance-empty-'));
  await writeFile(path.join(empty, 'Weights.mat'), 'data');
  await assert.rejects(librarySourceDigest(empty), /holds no Modelica source/);
  await rm(empty, {recursive: true, force: true});
});

test('a record names a model, a full commit, a sha256 digest and the transpiler', () => {
  const record = {model: 'M', rumocaCommit: commit, librarySha256: 'f'.repeat(64), jcoTranspile: JCO_TRANSPILE_VERSION};
  assert.deepEqual(provenance(record), record);
  assert.throws(() => provenance({...record, model: ''}), /model is not named/);
  assert.throws(() => provenance({...record, rumocaCommit: 'abc123'}), /full commit/);
  assert.throws(() => provenance({...record, librarySha256: 'f'.repeat(63)}), /sha256/);
  assert.throws(() => provenance({...record, jcoTranspile: undefined}), /jco-transpile version is not named/);
});

test('a runtime is published only when it was built by this checkout, from this library source, with the pinned transpiler', async () => {
  const here = {rumocaCommit: commit, librarySha256: 'f'.repeat(64), jcoTranspile: JCO_TRANSPILE_VERSION};
  // The version the build installs, so the one a runtime records, is the one accepted.
  const {devDependencies} = JSON.parse(await readFile(new URL('../package.json', import.meta.url), 'utf8'));
  assert.equal(devDependencies['@bytecodealliance/jco-transpile'], JCO_TRANSPILE_VERSION);
  const manifest = builtFrom => ({index: 'M.fmu.json', sha256: '0'.repeat(64), builtFrom});
  assert.deepEqual(requireBuiltFrom(manifest({model: 'M', ...here}), here, 'R'), {model: 'M', ...here});
  assert.throws(() => requireBuiltFrom(manifest(undefined), here, 'R'), /records no build provenance/);
  assert.throws(() => requireBuiltFrom(manifest({model: 'M', ...here, rumocaCommit: other}), here, 'R'), /built by rumoca b+, not this checkout/);
  assert.throws(() => requireBuiltFrom(manifest({model: 'M', ...here, librarySha256: 'e'.repeat(64)}), here, 'R'), /library source e+, not this checkout/);
  assert.throws(() => requireBuiltFrom(manifest({model: 'M', ...here, jcoTranspile: '0.22.0'}), here, 'R'), /transpiled by jco-transpile 0\.22\.0, not the pinned/);
  assert.throws(() => requireBuiltFrom(manifest({model: 'M', ...here, jcoTranspile: undefined}), here, 'R'), /jco-transpile version is not named/);
});

test('viewer effects must come from generated material programs', async () => {
  const {checkViewerProgram}=await import('../check-viewer-provenance.mjs');
  const check=text=>checkViewerProgram('adapter.mjs',Buffer.from(text));
  check('device.createShaderModule({code:bindings})');
  for(const text of ['@fragment fn shade()', 'void main() {}', 'float effect(float x)', 'T.ShaderChunk.lights = effect',
    'material.fragmentShader.replace(hook,code)', '#include <begin_vertex>']){
    assert.throws(()=>check(text),/local shader/);
  }
  assert.throws(()=>checkViewerProgram('atmosphere.js',Buffer.from('void main() {}')),/local shader/);
});
