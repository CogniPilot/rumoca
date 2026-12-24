// Check the archive emitted by the FMI-LS-Wasm Co-Simulation target.
import assert from 'node:assert/strict';
import {execFileSync} from 'node:child_process';
import {readFile} from 'node:fs/promises';
import {fileURLToPath} from 'node:url';
import {LS_NAME, REQUIRED_EXPORTS, componentInterface, readLayeredManifest, readModelDescription, readZip} from './build-runtime.mjs';

const schemaDirectory = new URL('../../crates/rumoca/tests/fixtures/fmi-ls-wasm-schema/', import.meta.url);
const decoder = new TextDecoder('utf-8', {fatal: true});

function validateXml(bytes, schema) {
  const schemaPath = fileURLToPath(new URL(schema, schemaDirectory));
  execFileSync('xmllint', ['--nonet', '--noout', '--schema', schemaPath, '-'], {input: bytes});
}

async function validateFmu(archive) {
  const entries = readZip(await readFile(archive));
  const required = name => {
    const bytes = entries.get(name);
    assert(bytes, `missing ${name}`);
    return bytes;
  };
  const xml = required('modelDescription.xml');
  const manifest = required(`extra/${LS_NAME}/manifest.xml`);
  validateXml(xml, 'fmi3ModelDescription.xsd');
  validateXml(manifest, 'fmi3LayeredStandardManifest.xsd');

  const model = readModelDescription(decoder.decode(xml));
  assert.equal(model.fmiVersion, '3.0', 'FMI 3.0.2 FMUs declare fmiVersion="3.0"');
  const layered = readLayeredManifest(decoder.decode(manifest));
  assert.equal(layered.version, '0.1.0', 'expected the version of the pinned Wasm draft');

  const component = required(`binaries/wasm32-wasip2/${model.modelIdentifier}.wasm`);
  execFileSync('wasm-tools', ['validate', '-'], {input: component});
  const wit = execFileSync('wasm-tools', ['component', 'wit', '--no-docs'], {input: component, encoding: 'utf8'});
  const world = componentInterface(wit);
  assert.deepEqual(world.exports, [...REQUIRED_EXPORTS].sort(), 'expected the Co-Simulation component exports');
  console.log(`FMI 3.0.2 schema and FMI-LS-Wasm draft archive checks passed for ${model.modelName}`);
}

const archives = process.argv.slice(2);
assert(archives.length, 'Usage: node packages/sim/check-fmu-compliance.mjs FILE.fmu [FILE.fmu ...]');
for (const archive of archives) {
  try {
    await validateFmu(archive);
  } catch (error) {
    throw new Error(`FMI compliance check failed for ${archive}: ${error.message}`, {cause: error});
  }
}
