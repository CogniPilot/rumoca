import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { lstatSync, mkdtempSync, readFileSync, readdirSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import test from 'node:test';

const repo = fileURLToPath(new URL('../../', import.meta.url));
const ci = readFileSync(join(repo, '.github/workflows/ci.yml'), 'utf8');

test('the release zip holds a portable library with world, entity, and shared content', () => {
  const out = mkdtempSync(join(tmpdir(), 'rumoca-library-'));
  try {
    execFileSync(process.execPath, [join(repo, 'infra/modelica_models/package-library.mjs'), '1.2.3', out]);
    assert.deepEqual(readdirSync(out), ['rumoca-library-1.2.3.zip']);
    execFileSync('unzip', ['-q', join(out, 'rumoca-library-1.2.3.zip'), '-d', out]);
    const library = join(out, 'rumoca-library-1.2.3');
    const entries = readdirSync(library, {recursive: true, withFileTypes: true});
    assert.equal(entries.some(entry => entry.isSymbolicLink()), false);
    for (const [source, target] of [
      ['content/worlds/Utility/Empty/World.mo', 'Rumoca/Worlds/Empty/World.mo'],
      ['content/entities/GroundVehicle/Defender110/Drive.mo', 'Rumoca/Entities/GroundVehicle/Defender110/Drive.mo'],
      ['content/shared/audio/index.json', 'Rumoca/Worlds/Resources/Audio/index.json'],
      ['content/shared/wrecks/yatush/dive.glb', 'Rumoca/Marine/Resources/Wrecks/yatush/dive.glb'],
      ['content/tests/CityWall.mo', 'Rumoca/Tests/CityWall.mo'],
    ]) assert.deepEqual(readFileSync(join(library, target)), readFileSync(join(repo, source)));
    assert.equal(entries.some(entry => entry.name === 'coastal-drive'), false);
    const [title, blank, line] = readFileSync(join(library, 'Rumoca', 'README.md'), 'utf8').split('\n');
    assert.match(title, /^# Rumoca Library$/);
    assert.equal(blank, '');
    assert.match(line, /^Vendor independent/);
  } finally {
    rmSync(out, { recursive: true, force: true });
  }
});

test('the core assembles without optional content and the checkout has no aliases', () => {
  const out = mkdtempSync(join(tmpdir(), 'rumoca-core-'));
  try {
    const assembled = join(out, 'modelica');
    const core = join(repo, 'modelica/Rumoca');
    execFileSync(process.execPath, [join(repo, 'content/assemble-library.mjs'), assembled]);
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
  assert.match(deploy, /--notes "The Rumoca Library is vendor independent/);
  const checks = ci.slice(ci.indexOf('\n  modelica-library:\n'), ci.indexOf('\n  kani:\n'));
  assert.match(checks, /package-library\.mjs check target\/rumoca-library\n/);
  assert.match(checks, /ModelicaStandardLibrary-4\.1\.0 target\/rumoca-library\/rumoca-library-check\n/);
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
    });
    // The release job attaches a file of exactly that name to the release of that tag.
    const deploy = ci.slice(ci.indexOf('\n  deploy:\n'));
    assert.match(deploy, /package-library\.mjs "\$\{tag#v\}" release-assets/);
    assert.match(readFileSync(join(repo, 'infra/modelica_models/package-library.mjs'), 'utf8'), /const name = 'rumoca-library-' \+ version;/);
    const page = readFileSync(join(out, 'catalog.mjs'), 'utf8');
    assert.match(page, /\$\("download"\)\.href=release\.archive;\$\("download"\)\.textContent='Download release '\+release\.version;/);
  } finally {
    rmSync(out, { recursive: true, force: true });
  }
});

test('the model browser catalogs every system folder that declares a system', () => {
  const out = mkdtempSync(join(tmpdir(), 'rumoca-model-browser-systems-'));
  try {
    execFileSync(process.execPath, [join(repo, 'packages/model-browser/build.mjs'), out, '--catalog-only']);
    const catalog = new Set(JSON.parse(readFileSync(join(out, 'catalog.json'), 'utf8')).map(item => item.id));
    const systems = join(repo, 'modelica/Rumoca/Systems');
    const packages = path => readdirSync(path, { withFileTypes: true })
      .filter(entry => entry.isDirectory() && readdirSync(join(path, entry.name)).includes('package.mo'))
      .map(entry => entry.name);
    const declared = packages(systems).flatMap(category => packages(join(systems, category))
      .filter(folder => readdirSync(join(systems, category, folder))
        .some(file => file.endsWith('.mo') && /\bextends\s+Rumoca\.Simulation\.Robotics\.PartialSystem\b/
          .test(readFileSync(join(systems, category, folder, file), 'utf8'))))
      .map(folder => `Systems.${category}.${folder}`));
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
    const audio = join(repo, 'modelica/Rumoca/Worlds/Resources/Audio');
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
