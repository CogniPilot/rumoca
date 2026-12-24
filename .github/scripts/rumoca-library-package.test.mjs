import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { lstatSync, mkdirSync, mkdtempSync, readFileSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import test from 'node:test';

const repo = fileURLToPath(new URL('../../', import.meta.url));
const ci = readFileSync(join(repo, '.github/workflows/ci.yml'), 'utf8');

test('the core and Standard Pack release zips each install independently', () => {
  const out = mkdtempSync(join(tmpdir(), 'rumoca-library-'));
  try {
    const script = join(repo, 'infra/modelica_models/package-library.mjs');
    execFileSync(process.execPath, [script, '1.2.3', out]);
    execFileSync(process.execPath, [script, '1.2.3', out, '--standard']);
    assert.deepEqual(readdirSync(out), ['rumoca-library-1.2.3.zip', 'rumoca-standard-1.2.3.zip']);
    for (const name of ['library', 'standard'])
      execFileSync('unzip', ['-q', join(out, 'rumoca-' + name + '-1.2.3.zip'), '-d', out]);
    const core = join(out, 'rumoca-library-1.2.3');
    const bundle = join(out, 'rumoca-standard-1.2.3');
    assert.deepEqual(readdirSync(core).sort(), ['LICENSE','NOTICE','Rumoca']);
    assert.ok(readFileSync(join(core, 'Rumoca/FFT/package.mo')).length > 0);
    const standard = join(bundle, 'RumPakStd');
    const source = join(repo, 'modelica/packs/RumPakStd');
    for (const name of ['Worlds/Empty/World.mo', 'Worlds/CoastalDrive/Drive.mo',
      'Entities/Defender110/Drive.mo', 'Resources/Audio/index.json',
      'Resources/Wrecks/yatush/dive.glb', 'Tests/CityWall.mo']) {
      assert.deepEqual(readFileSync(join(standard, name)), readFileSync(join(source, name)));
    }
    assert.equal(readdirSync(bundle, {recursive: true, withFileTypes: true}).some(entry => entry.isSymbolicLink()), false);
    const declaration = readFileSync(join(bundle, 'Rumoca/package.mo'), 'utf8');
    assert.match(declaration, /version="1\.2\.3"/);
    assert.equal(declaration, readFileSync(join(core, 'Rumoca/package.mo'), 'utf8'));
    assert.equal(JSON.parse(readFileSync(join(standard, 'source-pack.json'), 'utf8')).requiresRumoca, '1.2.3');
  } finally {
    rmSync(out, {recursive: true, force: true});
  }
});

test('the assembler refuses an incompatible core version and colliding namespaces', () => {
  const out = mkdtempSync(join(tmpdir(), 'rumoca-pack-validation-'));
  const script = join(repo, 'modelica/packs/assemble-library.mjs');
  try {
    const pack = join(out, 'RumPakStd');
    mkdirSync(pack);
    const manifest = join(pack, 'source-pack.json');
    writeFileSync(manifest, JSON.stringify({id:'test', package:'RumPakStd', requiresRumoca:'999.9.9'}));
    writeFileSync(join(pack, 'package.mo'), 'within; package RumPakStd end RumPakStd;');
    assert.throws(() => execFileSync(process.execPath, [script, join(out, 'mismatch'), manifest], {stdio:'pipe'}),
      error => /requires Rumoca 999\.9\.9/.test(String(error.stderr)));
    writeFileSync(manifest, JSON.stringify({id:'test', package:'RumPakStd'}));
    assert.throws(() => execFileSync(process.execPath, [script, join(out, 'duplicate'), '--builtin', manifest], {stdio:'pipe'}),
      error => /Duplicate Modelica package: RumPakStd/.test(String(error.stderr)));
  } finally {
    rmSync(out, {recursive: true, force: true});
  }
});
test('the core assembles without optional content and the checkout has no aliases', () => {
  const out = mkdtempSync(join(tmpdir(), 'rumoca-core-'));
  try {
    const assembled = join(out, 'modelica');
    const core = join(repo, 'modelica/Rumoca');
    execFileSync(process.execPath, [join(repo, 'modelica/packs/assemble-library.mjs'), assembled]);
    for (const name of ['Worlds', 'Entities', 'Marine/Resources/Wrecks']) {
      assert.throws(() => readFileSync(join(core, name)), {code: 'ENOENT'});
      assert.throws(() => readFileSync(join(assembled, 'Rumoca', name)), {code: 'ENOENT'});
    }
    assert.doesNotMatch(readFileSync(join(assembled, 'Rumoca/package.order'), 'utf8'), /^(Worlds|Entities|Tests)$/m);
  } finally {
    rmSync(out, {recursive: true, force: true});
  }
});

test('the release attaches the zip, and the library checks run on its contents', () => {
  const deploy = ci.slice(ci.indexOf('\n  deploy:\n'));
  assert.match(deploy, /infra\/modelica_models\/package-library\.mjs "\$\{tag#v\}" release-assets/);
  const checks = ci.slice(ci.indexOf('\n  modelica-library:\n'), ci.indexOf('\n  kani:\n'));
  assert.match(checks, /package-library\.mjs 0\.0\.0 target\/rumoca-library --standard\n/);
  assert.match(checks, /ModelicaStandardLibrary-4\.1\.0 target\/rumoca-library\/rumoca-standard-0\.0\.0\n/);
});

test('the model browser links the release zip of the workspace version and holds no copy of it', () => {
  const out = mkdtempSync(join(tmpdir(), 'rumoca-model-browser-'));
  try {
    execFileSync(process.execPath, [join(repo, 'packages/model-browser/build.mjs'), out, '--catalog-only']);
    const files = readdirSync(out, { recursive: true });
    assert.deepEqual(files.filter(file => file.endsWith('.zip')), []);
    const version = /^\[workspace\.package\]\nversion = "([^"]+)"/m.exec(readFileSync(join(repo, 'Cargo.toml'), 'utf8'))[1];
    assert.deepEqual(JSON.parse(readFileSync(join(out, 'release.json'), 'utf8')), {
      version,
      archive: `https://github.com/CogniPilot/rumoca/releases/download/v${version}/rumoca-library-${version}.zip`,
      standardArchive: `https://github.com/CogniPilot/rumoca/releases/download/v${version}/rumoca-standard-${version}.zip`,
    });
    // The release job attaches a file of exactly that name to the release of that tag.
    const deploy = ci.slice(ci.indexOf('\n  deploy:\n'));
    assert.match(deploy, /package-library\.mjs "\$\{tag#v\}" release-assets/);
    const page = readFileSync(join(out, 'catalog.mjs'), 'utf8');
    assert.match(page, /\$\("download"\)\.href=release\.archive;\$\("download"\)\.textContent='Download library '\+release\.version;/);
  } finally {
    rmSync(out, { recursive: true, force: true });
  }
});

test('the model browser catalogs every standard entity folder that declares a system', () => {
  const out = mkdtempSync(join(tmpdir(), 'rumoca-model-browser-systems-'));
  try {
    execFileSync(process.execPath, [join(repo, 'packages/model-browser/build.mjs'), out, '--catalog-only']);
    const catalog = new Set(JSON.parse(readFileSync(join(out, 'catalog.json'), 'utf8')).map(item => item.id));
    const entities = join(repo, 'modelica/packs/RumPakStd/Entities');
    const declared = readdirSync(entities, { withFileTypes: true }).filter(folder => folder.isDirectory()
      && readdirSync(join(entities, folder.name)).some(file => file.endsWith('.mo')
        && /\bextends\s+Rumoca\.Simulation\.Robotics\.PartialSystem\b/
          .test(readFileSync(join(entities, folder.name, file), 'utf8'))))
      .map(folder => `Entities.${folder.name}`);
    assert.ok(declared.length > 0);
    // A folder with a system variant is a system: it must not drop out of the
    // catalog because its entry model went missing.
    for (const folder of declared) {
      assert.ok([...catalog].some(id => id.startsWith(folder + '.')), folder);
    }
  } finally {
    rmSync(out, { recursive: true, force: true });
  }
});

test('the model browser publishes the library recordings as files, byte for byte', () => {
  const out = mkdtempSync(join(tmpdir(), 'rumoca-model-browser-audio-'));
  try {
    execFileSync(process.execPath, [join(repo, 'packages/model-browser/build.mjs'), out, '--catalog-only']);
    const audio = join(repo, 'modelica/packs/RumPakStd/Resources/Audio');
    const files = readdirSync(audio, { recursive: true }).filter(file => !lstatSync(join(audio, file)).isDirectory());
    assert.ok(files.some(file => file.endsWith('.mp3')));
    assert.ok(!lstatSync(join(out, 'audio')).isSymbolicLink());
    for (const file of files) {
      const published = join(out, 'audio', file);
      assert.ok(lstatSync(published).isFile(), file);
      assert.ok(readFileSync(published).equals(readFileSync(join(audio, file))), file);
    }
  } finally {
    rmSync(out, { recursive: true, force: true });
  }
});

test('the reference indexes Git source revisions and the catalog browses flat pack classes', () => {
  const out = mkdtempSync(join(tmpdir(), 'rumoca-model-reference-'));
  try {
    execFileSync(process.execPath, [join(repo, 'packages/model-browser/build.mjs'), out]);
    const versions = JSON.parse(readFileSync(join(out, 'versions.json'), 'utf8'));
    assert.equal(versions[0].name, 'main');
    for (const {name,revision} of versions) {
      const ref = name === 'main' ? process.env.RUMOCA_DOCS_MAIN_REF ?? 'HEAD' : 'refs/tags/' + name;
      assert.equal(revision, execFileSync('git', ['rev-parse', ref+'^{commit}'], {cwd:repo,encoding:'utf8'}).trim());
      const sources = JSON.parse(readFileSync(join(out,'ref',revision+'.json'),'utf8'));
      assert.ok(sources.includes('modelica/Rumoca/package.mo'));
    }
    const items = JSON.parse(readFileSync(join(out,'catalog.json'),'utf8'));
    const traffic = items.find(item=>item.model==='RumPakStd.Systems.TrafficLights');
    assert.deepEqual(traffic.tags,['World']);
    const labs = items.filter(item=>item.kind==='Worlds' && item.tags.includes('Labs'));
    assert.deepEqual(labs.map(item=>item.model),[
      'RumPakStd.Worlds.AucklandTwistedWindTunnel.World',
      'RumPakStd.Worlds.IihrWaveBasin.World',
    ]);
  } finally {
    rmSync(out, {recursive:true,force:true});
  }
});
