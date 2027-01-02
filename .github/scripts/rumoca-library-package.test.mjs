import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import { existsSync, lstatSync, mkdirSync, mkdtempSync, readFileSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { gunzipSync } from 'node:zlib';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import test from 'node:test';

const repo = fileURLToPath(new URL('../../', import.meta.url));
const ci = readFileSync(join(repo, '.github/workflows/ci.yml'), 'utf8');
const readDocumentation = (out,name,directory = 'documentation') =>
  JSON.parse(gunzipSync(readFileSync(join(out,directory,name+'.json.gz'))));
const scenes = [
  ['Entities/Rdd2/Resources/Visualization/rdd2.glb', 'Entities.Rdd2.Plant', 'RDD2_Airframe'],
  ['Entities/SeaRaySundancer320/Resources/Visualization/sundancer-320.glb', 'Entities.SeaRaySundancer320.Plant', 'Steering_wheel_pivot'],
  ['Entities/Hobie16/Resources/Visualization/hobie-rigged.glb', 'Entities.Hobie16.Plant', 'CrewCentre'],
  ['Entities/PilothouseSloop/Resources/Visualization/PilothouseSloop.glb', 'Entities.PilothouseSloop.Plant', 'Rudder'],
  ['Entities/BoschMicFusion9000/Resources/Visualization/BoschMicFusion9000.glb', 'Entities.BoschMicFusion9000.Plant', 'Mount'],
  ['Worlds/PurdueAirport/Resources/Visualization/PurdueAirport.glb', 'Worlds.PurdueAirport.World', '10/28 surveyed asphalt'],
  ['Entities/Cubs2/Resources/Visualization/Cubs2.glb', 'Entities.Cubs2.Plant', 'Airframe'],
  ['Entities/Resources/Visualization/Buoy/Buoy.glb', 'Entities.Buoy', 'Buoy'],
  ['Entities/F16/Resources/Visualization/F16.glb', 'Entities.F16.F16', 'MainGearDoorLeft'],
  ['Entities/F16/Resources/Visualization/F16-game.glb', 'Entities.F16.F16', 'Pylon'],
];

const standardCharts = [
  ['AucklandTwistedWindTunnel', 'chart.png'],
  ['City', 'chart.png'],
  ['Farm', 'chart.png'],
  ['IihrWaveBasin', 'chart.png'],
  ['McAllisterPark', 'chart.png'],
  ['Ocean', 'chart.png'],
  ['PurdueAirport', 'chart.jpg'],
];

function verifyChart(path) {
  const data = readFileSync(path);
  if (path.endsWith('.jpg')) {
    assert.equal(data.readUInt16BE(0), 0xffd8, path);
    assert.equal(data.readUInt16BE(data.length - 2), 0xffd9, path);
  } else {
    assert.equal(data.toString('hex', 0, 8), '89504e470d0a1a0a', path);
    assert.ok(data.readUInt32BE(16) > 0 && data.readUInt32BE(20) > 0, path);
    assert.equal(data.toString('ascii', data.length - 8, data.length - 4), 'IEND', path);
  }
}

function verifyScene(data, root) {
  assert.equal(data.toString('ascii', 0, 4), 'glTF');
  assert.equal(data.readUInt32LE(8), data.length);
  const scene = JSON.parse(data.toString('utf8', 20, 20 + data.readUInt32LE(12)));
  assert.ok(scene.scenes[0].nodes.some(node => scene.nodes[node].name === root), root);
  assert.ok(scene.meshes.length > 0);
}

test('Modelica libraries contain no JavaScript sources or templates', () => {
  const files = readdirSync(join(repo, 'modelica'), {recursive: true});
  assert.deepEqual(files.filter(name => /\.[cm]?jsx?(?:\.jinja2?)?$/i.test(name)), []);
});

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
    for (const [path, , root] of scenes) {
      verifyScene(readFileSync(join(standard, path)), root);
    }
    for (const [world, file] of standardCharts) {
      verifyChart(join(standard, 'Worlds', world, 'Resources/Visualization', file));
    }
    for (const file of ['Entities/F16/Resources/Audio/engine-start.opus',
      'Entities/F16/Resources/Audio/chaff.opus', 'Resources/Audio/Effects/impact.opus',
      'Resources/Audio/Effects/multirotor.opus',
      'Entities/F16/Resources/Audio/com2-af-bella.opus', 'Entities/F16/Resources/Audio/alert-chaff.opus',
      'Resources/Audio/Effects/alert-stall.opus']) {
      assert.equal(readFileSync(join(standard, file)).toString('ascii', 0, 4), 'OggS');
    }
    const sky = join(standard, 'Resources/Astronomy');
    const digest = file => createHash('sha256').update(readFileSync(join(sky, file))).digest('hex');
    const catalog = readFileSync(join(standard, 'Astronomy/Hipparcos.mo'), 'utf8');
    assert.ok(catalog.includes(digest('hipparcos.bin')));
    assert.ok(!readdirSync(sky).some(file=>file.endsWith('.tdat.gz') || file.endsWith('.csv')));
    assert.equal(digest('hipparcos.bin'), '25b386588ae26afb470a45ad98298f350f5fd6127f6886450e31793337d6eb78');
    const atlas = readFileSync(join(sky, 'starmap.png'));
    assert.equal(atlas.toString('ascii', 1, 4), 'PNG');
    assert.deepEqual([atlas.readUInt32BE(16), atlas.readUInt32BE(20), atlas[24], atlas[25]], [192, 96, 8, 2]);
    for (const name of ['Worlds/Empty/World.mo', 'Worlds/CoastalDrive/Drive.mo',
      'Entities/Defender110/Drive.mo', 'Entities/Hobie16/Resources/Weights.mat', 'Resources/Audio/index.json',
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
  const script = join(repo, 'infra/modelica_models/assemble-library.mjs');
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
    execFileSync(process.execPath, [join(repo, 'infra/modelica_models/assemble-library.mjs'), assembled]);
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
  const deploy = ci.slice(ci.indexOf('\n  qualify-release:\n'), ci.indexOf('\n  deploy-pages:\n'));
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
    for (const [path, directory, root] of scenes) {
      const archive = join(out, 'models', directory, path.split('/').at(-1) + '.gz');
      verifyScene(gunzipSync(readFileSync(archive)), root);
    }
    const charts = standardCharts.map(([world, file]) => [`Worlds.${world}.World`, file]);
    charts.push(['RumPakCities.Worlds.Indianapolis.World', 'chart.jpg']);
    const catalog = JSON.parse(readFileSync(join(out, 'catalog.json'), 'utf8'));
    for (const [id, file] of charts) {
      const world = catalog.find(item => item.id === id);
      const chart = world?.resources.find(resource => resource.name === file);
      assert.equal(chart?.url, `models/${id}/${file}`, id);
      verifyChart(join(out, chart.url));
    }
    const version = /^\[workspace\.package\]\nversion = "([^"]+)"/m.exec(readFileSync(join(repo, 'Cargo.toml'), 'utf8'))[1];
    assert.deepEqual(JSON.parse(readFileSync(join(out, 'release.json'), 'utf8')), {
      version,
      archive: `https://github.com/CogniPilot/rumoca/releases/download/v${version}/rumoca-library-${version}.zip`,
      standardArchive: `https://github.com/CogniPilot/rumoca/releases/download/v${version}/rumoca-standard-${version}.zip`,
    });
    // The release job attaches a file of exactly that name to the release of that tag.
    const deploy = ci.slice(ci.indexOf('\n  qualify-release:\n'), ci.indexOf('\n  deploy-pages:\n'));
    assert.match(deploy, /package-library\.mjs "\$\{tag#v\}" release-assets/);
    assert.match(readFileSync(join(out, 'index.html'), 'utf8'), /src="library-shell\.mjs"/);
    const shell = readFileSync(join(out, 'library-shell.mjs'), 'utf8');
    assert.ok(shell.includes("[['download',release.archive],['standard',release.standardArchive]]"));
    assert.match(shell, /link\.href=url;/);
    assert.ok(shell.includes("if (id==='download') link.textContent=widgets[id].label+' '+release.version;"));
    assert.match(shell, /link\.hidden=false;/);
  } finally {
    rmSync(out, { recursive: true, force: true });
  }
});

test('the model browser documents all public entries and pairs every ECS component', async () => {
  const {documentGroup,documentedClass} = await import('../../packages/model-browser/reference-sources.mjs');
  const out = mkdtempSync(join(tmpdir(), 'rumoca-model-browser-systems-'));
  try {
    execFileSync(process.execPath, [join(repo, 'packages/model-browser/build.mjs'), out, '--catalog-only']);
    const read = file => JSON.parse(readFileSync(join(out,file),'utf8'));
    const pack = read('catalog.json');
    const core = read('documentation/catalog.json');
    const history = JSON.parse(readFileSync(join(repo,'modelica/packs/component-interfaces.json'),'utf8'));
    assert.deepEqual(core.filter(item=>item.kind==='Components').map(item=>item.id).sort(),
      Object.keys(history).sort());
    assert.ok(core.some(item=>item.id==='Rumoca.Simulation.Systems.Render'));
    const groups = new Map();
    for (const item of [...pack,...core]) {
      const name = documentGroup(item.model);
      if (!groups.has(name)) groups.set(name,new Map(readDocumentation(out,name).map(e=>[e.id,e])));
      const classes = groups.get(name);
      const entry = classes.get(item.model);
      assert.ok(entry,item.model);
      assert.match(documentedClass(classes,entry).info??'',/<html>.*<p[ >]/is,item.model);
      if (item.kind!=='Components') continue;
      assert.equal(classes.get(item.slot)?.kind,'Connector',item.slot);
      assert.match(classes.get(item.slot).info??'',/<html>.*<p[ >]/is,item.slot);
      for (const field of item.fields) assert.ok(field.description,item.id+'.'+field.name);
      assert.deepEqual(Object.fromEntries(item.fields.map(f=>[f.name,f.type])),history[item.id][item.version]);
    }
    const catalog = new Set(pack.map(item => item.id));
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
    assert.deepEqual(files.filter(file => /^Effects\/.*\.(wav|ogg|flac|mp3)$/i.test(file)), []);
    assert.ok(files.includes('Effects/gear-lock.opus'));
    for (const path of ['Entities.F16.F16/audio/lock.opus', 'Worlds.Ocean.World/audio/glass-breaking.opus',
      'Entities.Microduck.Robot/audio/skate-level-up.opus', 'Entities.Defender110.Plant/audio/tire-roll.opus']) {
      assert.equal(readFileSync(join(out, 'models', path)).toString('ascii', 28, 36), 'OpusHead');
    }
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

test('the page reads the packed documentation back exactly as it was written', async () => {
  const {writeHeaders} = await import('../../packages/model-browser/reference-build.mjs');
  const {documentationGroup,fetchDocumentation} = await import('../../packages/model-browser/reference-sources.mjs');
  const out = mkdtempSync(join(tmpdir(), 'rumoca-documentation-'));
  const original = globalThis.fetch;
  try {
    const entries = new Map(['Rumoca','Rumoca.Marine','Rumoca.Marine.Hull'].map(id => [id,{
      id, parent:id.split('.').slice(0,-1).join('.'), path:'modelica/Rumoca/package.mo', kind:'Package',
      description:'About '+id, info:'<html><p>Drag \u03c1 "v\u00b2" & \ud83d\ude80\n</p></html>', line:1, endLine:9, members:[],
    }]));
    writeHeaders(join(out,'documentation'),entries);
    assert.deepEqual(readdirSync(join(out,'documentation')).sort(),
      ['Rumoca.Marine.json.gz','Rumoca.json.gz','index.json.gz']);
    const marine = [entries.get('Rumoca.Marine'),entries.get('Rumoca.Marine.Hull')];
    const text = file => gunzipSync(readFileSync(join(out,'documentation',file))).toString('utf8');
    assert.equal(text('Rumoca.Marine.json.gz'),JSON.stringify(marine));
    // One host serves the packed bytes; another declares them, so the browser unpacks them.
    for (const declared of [false,true]) {
      globalThis.fetch = async path => {
        if (!existsSync(join(out,path))) return new Response(null,{status:404});
        const bytes = readFileSync(join(out,path));
        return declared ? new Response(gunzipSync(bytes),{headers:{'content-encoding':'gzip'}}) : new Response(bytes);
      };
      assert.deepEqual([...await documentationGroup('Rumoca.Marine.Hull')],marine.map(entry => [entry.id,entry]));
      assert.deepEqual((await fetchDocumentation('documentation','index')).map(entry => entry.id),[...entries.keys()]);
      await assert.rejects(documentationGroup('Rumoca.Absent'),/Rumoca\.Absent is unavailable \(404\)/);
    }
  } finally {
    globalThis.fetch = original;
    rmSync(out,{recursive:true,force:true});
  }
});

test('local documentation follows class ownership, public fields and Modelica string expressions', async () => {
  const {buildPreviewReference, referenceEntries} = await import('../../packages/model-browser/reference-build.mjs');
  const work = mkdtempSync(join(tmpdir(), 'rumoca-reference-'));
  try {
    const out = join(work,'library');
    const path = 'modelica/Rumoca/package.mo';
    const source = String.raw`within;
package Rumoca "Library"
  // Documentation(info="not documentation")
  record Header "Nested header"
    parameter Real gain = 1 "Scale";
    Real values[2] "Measurements";
  protected
    Real hidden;
    annotation(Documentation(info="<html><p>Nested \"text\" α</p></html>"));
  end Header;
protected
  model Hidden end Hidden;
  annotation(Documentation(info="<html><p>Parent " + "only</p></html>",revisions="<b>Updated</b>"));
end Rumoca;
`;
    execFileSync('git',['init','-q',work]);
    mkdirSync(join(work,'modelica/Rumoca'),{recursive:true});
    writeFileSync(join(work,path),source);
    buildPreviewReference({repo:work,out,browserSource:join(repo,'packages/model-browser')});
    const classes = referenceEntries(work);
    assert.deepEqual([...classes.keys()],['Rumoca','Rumoca.Header']);
    assert.equal(classes.get('Rumoca').info,'<html><p>Parent only</p></html>');
    assert.equal(classes.get('Rumoca').revisions,'<b>Updated</b>');
    const nested = classes.get('Rumoca.Header');
    assert.equal(nested.info,'<html><p>Nested "text" α</p></html>');
    assert.deepEqual(nested.members.map(({name,role,type})=>[name,role,type]),[
      ['gain','parameter','Real'],['values','field','Real[]'],
    ]);
    const [version] = JSON.parse(readFileSync(join(out,'versions.json'),'utf8'));
    const [header] = readDocumentation(out,'Rumoca.Header',version.documentation);
    assert.deepEqual(header,nested);
    assert.equal(readFileSync(join(out,'ref',version.revision,path),'utf8'),source);
  } finally {
    rmSync(work,{recursive:true,force:true});
  }
});

test('the reference indexes Git source revisions and the catalog browses flat pack classes', () => {
  const out = mkdtempSync(join(tmpdir(), 'rumoca-model-reference-'));
  try {
    execFileSync(process.execPath, [join(repo, 'packages/model-browser/build.mjs'), out, '--main-ref', 'HEAD']);
    const versions = JSON.parse(readFileSync(join(out, 'versions.json'), 'utf8'));
    assert.equal(versions[0].name, 'main');
    for (const {name,revision} of versions) {
      const ref = name === 'main' ? 'HEAD' : 'refs/tags/' + name;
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
