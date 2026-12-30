import assert from 'node:assert/strict';
import {readdir} from 'node:fs/promises';
import {extname} from 'node:path';
import test from 'node:test';

const entities = new URL('../../../modelica/packs/RumPakStd/Entities/', import.meta.url);

test('entity packages contain Modelica and assets, with host and build programs kept outside', async () => {
  const programs = /^(?:\.[cm]?[jt]sx?|\.html?|\.rs|\.py[co]?|\.lua|\.sh|\.wasm|\.exe|\.dll|\.so|\.dylib)$/;
  const files = await readdir(entities, {recursive:true, withFileTypes:true});
  assert.ok(files.some(f => f.name === 'package.mo'));
  const unexpected = files.filter(f => !f.isDirectory() && programs.test(extname(f.name).toLowerCase()));
  assert.deepEqual(unexpected.map(f => f.parentPath + '/' + f.name).sort(), []);
});