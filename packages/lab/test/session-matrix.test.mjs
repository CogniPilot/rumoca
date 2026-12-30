import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {gunzipSync, gzipSync} from 'node:zlib';
import {addSessions, prepareBrowser} from '../session-pack.mjs';
import {sessionAt,sessionsAt} from '../viewer/session-index.mjs';
import {copyFileSync, mkdirSync, mkdtempSync, readdirSync, readFileSync, rmSync, writeFileSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {join, posix} from 'node:path';
import {fileURLToPath, pathToFileURL} from 'node:url';
import {sessionFiles} from '../session-files.mjs';
import test from 'node:test';
import {checkSessions} from '../session-matrix.mjs';

test('published browser programs belong to an intact scene and the exact player', async t => {
  const directory = mkdtempSync(join(tmpdir(), 'rumoca-programs-'));
  t.after(() => rmSync(directory, {recursive:true, force:true}));
  const digest = value => createHash('sha256').update(value).digest('hex');
  const put = (name,contents) => writeFileSync(join(directory,name), contents);
  const image = Buffer.from('scene image');
  const scene = 'scene text';
  const sha256 = digest(image);
  const manifest = {schema:1,scene,sha256,world:'Site',entity:'Boat',spawn:'Dock',
    positionEnu:[0,1,2],heading:1,preset:false,links:[]};
  const collect = async () => {
    const files = new Map();
    await addSessions((name,asset)=>files.set(name,asset),directory,directory);
    const {placements:[entry]} = JSON.parse(files.get('sessions/index.json').text());
    assert.equal(files.get('sessions/' + sha256 + '.rumsim').file,join(directory,sha256+'.rumsim'));
    return {entry,files};
  };
  put('package.json','{"type":"module"}');
  put('rumoca_lab.js','export default ()=>{}; export class Player { static precompile(bytes) {return bytes;} }');
  put('rumoca_lab_bg.wasm','runtime');
  put(sha256 + '.rumsim',image);
  put(digest(scene)+'.json',JSON.stringify(manifest));
  assert.equal((await collect()).entry.browser,undefined);
  await assert.rejects(prepareBrowser(directory,directory,'Other'),/No sessions match/);
  await prepareBrowser(directory,directory,'Boat/Dock$');
  const {entry,files} = await collect();
  const block = files.get('sessions/' + entry.browser.sha256 + '.programs').file;
  assert.deepEqual(gunzipSync(readFileSync(block)),image);
  writeFileSync(block,'interrupted');
  assert.equal((await collect()).entry.browser,undefined);
  await prepareBrowser(directory,directory,'Boat');
  assert.deepEqual((await collect()).entry.browser,entry.browser);
  put('rumoca_lab_bg.wasm','next runtime');
  assert.equal((await collect()).entry.browser,undefined);
  put(sha256 + '.rumsim','damaged');
  await assert.rejects(collect(),/Damaged session/);
});

test('named spawns and fidelities can share one prepared scene', async t => {
  const folder = mkdtempSync(join(tmpdir(),'rumoca-spawns-'));
  t.after(()=>rmSync(folder,{recursive:true,force:true}));
  const put = (name,data) => writeFileSync(join(folder,name),data);
  put('package.json','{"type":"module"}');
  put('rumoca_lab.js','export default ()=>{}; export class Player { static precompile(bytes) {return bytes;} }');
  put('rumoca_lab_bg.wasm','runtime');
  const sha256 = createHash('sha256').update('image').digest('hex');
  put(sha256+'.rumsim','image');
  const world = {model:'Pack.Worlds.City.World'}, entity = {key:'Drone',visualization:{links:['Rotor']}};
  const scene = 'model PlacementScene\n  extends Pack.Worlds.City.Flight;\nend PlacementScene;\n';
  const point = id => ({id,positionENU:[0,0,0],heading:0});
  const placement = (spawn,fidelity) => JSON.stringify({schema:1,scene,sha256,
    world:world.model,entity:entity.key,spawn,fidelity,positionEnu:[0,0,0],heading:0,preset:false,
    links:entity.visualization.links});
  // Filenames shared with the native publisher's fixture.
  const door = 'c6cf7a6430d74b33ea34272b92f57b9fc1df0ffc1f6cb3c221801ad0fbff86e1.json';
  put(door,placement('door'));
  put('58165eaf42cbae3479e0dbb77f7bdf3168546c54d275cd4d07a6c1a4d3f67144.json',placement('stairs'));
  put('dc24c528e3daa4d173f7a25f35f3f67efb2ca891a4f4d5466a986b21937b1946.json',
    placement('stairs',{id:'medium',label:'Medium'}));
  const files = new Map();
  const collect = () => addSessions((name,file)=>files.set(name,file),folder,folder);
  await prepareBrowser(folder,folder,'Drone/stairs/medium$');
  await collect();
  const index = JSON.parse(files.get('sessions/index.json').text());
  assert.equal(index.placements.length,3);
  assert(index.placements.every(entry => entry.browser?.sha256 === index.placements[0].browser.sha256));
  assert.equal(sessionAt(index,world,entity,point('door')).spawn,'door');
  assert.equal(sessionAt(index,world,entity,point('stairs')).spawn,'stairs');
  assert.equal(sessionAt(index,world,entity,point('stairs'),'medium').fidelity.id,'medium');
  put(door,placement('other'));
  await assert.rejects(collect(),/Invalid session manifest/);
});

test('only requested plans inspect the checked browser image and unsupported hosts use the portable player', async t => {
  const directory=mkdtempSync(join(tmpdir(),'rumoca-planning-'));
  t.after(()=>rmSync(directory,{recursive:true,force:true}));
  const version='a'.repeat(16), player=join(directory,'sessions',version);
  mkdirSync(player,{recursive:true});
  copyFileSync(new URL('../viewer/session-player.mjs',import.meta.url),join(directory,'session-player.mjs'));
  copyFileSync(new URL('../viewer/gui-launcher.mjs',import.meta.url),join(directory,'gui-launcher.mjs'));
  writeFileSync(join(directory,'package.json'),'{"type":"module"}');
  writeFileSync(join(player,'rumoca_lab.js'),`
    export default function init() {}
    export class Player {
      constructor(bytes) {this.source=Buffer.from(bytes).toString();}
      static prepared(bytes) {return new Player(bytes);}
      static prepared_for_plan(bytes,digest,entity,preset,links,progress) {
        progress('binding');
        progress('initialization');
        return Object.assign(new Player(bytes),{digest:Buffer.from(digest).toString('hex')});
      }
      prepared_hardware_plan(profile,steps) {
        if (JSON.parse(profile).unsupported) throw Error('No graph');
        return JSON.stringify({digest:this.digest,steps});
      }
      hardware_plan(bytes) {return JSON.stringify({portable:bytes.length});}
    }
  `);
  const {openSession}=await import(pathToFileURL(join(directory,'session-player.mjs')));
  const {Player}=await import(pathToFileURL(join(player,'rumoca_lab.js')));
  const image=Buffer.from('image'), archive=gzipSync('programs');
  const describe=bytes=>({sha256:createHash('sha256').update(bytes).digest('hex'),bytes:bytes.length});
  const entry={...describe(image),browser:describe(archive),links:[]};
  const seen=[], reports=[], steps=[];
  t.mock.method(globalThis,'fetch',async url=>{
    seen.push(url.pathname.split('.').at(-1));
    return new Response(url.pathname.endsWith('.programs')?archive:image);
  });
  const load=async (profile,session=entry)=>{
    const create=await openSession(session,version,undefined,n=>steps.push(n),profile,x=>reports.push(x));
    return create();
  };
  assert.equal((await load(false)).digest,undefined);
  assert.equal((await load(true)).source,'programs');
  assert.deepEqual(reports,[]);
  steps.length=0;
  assert.equal((await load({})).source,'programs');
  assert.deepEqual(reports.pop(),{digest:entry.sha256,steps:7});
  assert.deepEqual(steps,[1,2,3,4,4]);
  assert.equal((await load({unsupported:true})).source,'programs');
  assert.match(reports.pop().unavailable,/No graph/);
  assert.deepEqual(seen,['programs','programs','programs','programs']);
  await assert.rejects(load({}, {...entry,browser:describe(image)}),/Damaged session/);
  assert.equal((await load({}, {...entry,browser:undefined})).source,'image');
  assert.deepEqual(reports.pop(),{portable:image.length});
  const stream=globalThis.DecompressionStream;
  try {
    globalThis.DecompressionStream=undefined;
    assert.equal((await load({})).source,'image');
  } finally {
    globalThis.DecompressionStream=stream;
  }
  delete Player.prepared_for_plan;
  assert.equal((await load({})).source,'image');
  assert.equal((await load(false)).source,'programs');
  assert.deepEqual(seen.slice(4),['programs','rumsim','rumsim','rumsim','programs']);
});

test('a model fidelity is scoped to one compatible placement with a full default', async t => {
  const directory = mkdtempSync(join(tmpdir(),'rumoca-variants-'));
  t.after(()=>rmSync(directory,{recursive:true,force:true}));
  const digest = data => createHash('sha256').update(data).digest('hex');
  const put = (name,contents) => writeFileSync(join(directory,name),contents);
  put('rumoca_lab.js','player');
  put('rumoca_lab_bg.wasm','runtime');
  const base = {schema:1,world:'Site',entity:'Boat',spawn:'Dock',positionEnu:[1,2,0],
    heading:1,preset:true,links:['Mast']};
  function make(scene, spec) {
    const sha256=digest(scene+' model');
    put(sha256+'.rumsim',scene+' model');
    put(digest(scene)+'.json',JSON.stringify({...base,scene,sha256,...spec}));
  }
  async function readIndex() {
    let index;
    await addSessions((name,file)=>{
      if (name==='sessions/index.json') index=JSON.parse(file.text());
    },directory,directory);
    return index;
  }
  const fidelity={id:'quick',label:'Quick'};
  make('learned',{fidelity});
  await assert.rejects(readIndex(),/matching default/);
  make('full',{});
  const index=await readIndex();
  // Order follows content digests, never a fidelity preference.
  index.placements.sort((a,b)=>Number(!!b.fidelity)-Number(!!a.fidelity));
  const args = [index,{model:'Site'},{key:'Boat',visualization:{links:['Mast']}},
    {id:'Dock',positionENU:[1,2,0],heading:1}];
  assert.equal(sessionsAt(...args).length,2);
  assert.equal(sessionAt(...args).scene,'full');
  assert.equal(sessionAt(...args,'quick').scene,'learned');
  assert.equal(sessionAt(...args,'absent'),undefined);
  make('learned',{fidelity,links:['other']});
  await assert.rejects(readIndex(),/matching default/);
  make('learned',{fidelity:{...fidelity,id:'full'}});
  await assert.rejects(readIndex(),/Invalid model fidelity/);
  make('learned',{fidelity});
  make('another',{fidelity});
  await assert.rejects(readIndex(),/Multiple prepared/);
});

test('session reports count every rejection, including strings thrown by Wasm', async t => {
  const directory = mkdtempSync(join(tmpdir(), 'rumoca-session-report-'));
  t.after(() => rmSync(directory, {recursive:true, force:true}));
  const report = join(directory, 'status.json');
  const failures = ['incompatible schema', new Error('missing output'), null, ''];
  const sites = [...failures, true].map((test, id) => ({name:'scene-' + id, id, test}));
  const run = checkSessions(sites, {jobs:2, report}, value => {
    if (value !== true) throw value;
    return {time:0.02, outputs:7};
  });
  await assert.rejects(run, {actual:failures.length, expected:0});
  const {pending, entries} = JSON.parse(readFileSync(report, 'utf8'));
  assert.equal(pending, 0);
  assert.equal(entries[0].error, 'incompatible schema');
  assert.equal(entries[1].error, 'missing output');
  assert(entries.slice(0, -1).every(row => row.error));
  assert.deepEqual(entries.at(-1), {id:4, time:0.02, outputs:7});
});

function scripts(root) {
  return readdirSync(root, {recursive:true})
    .filter(path => /\.[cm]?jsx?$/i.test(path))
    .map(path => path.replaceAll('\\','/'));
}

test('catalog JavaScript migration inventory', t => {
  const models = new URL('../../../modelica/', import.meta.url);
  const viewer = new URL('../viewer/', import.meta.url);
  assert.deepEqual(readdirSync(models, {recursive:true})
    .filter(path => /\.[cm]?[jt]sx?(?:\.jinja)?$/i.test(path)), [],
    'Keep browser scripts and templates outside the Modelica source tree');
  const files = scripts(viewer).filter(path => /^(entities|worlds|systems)\//.test(path));
  const remaining = new Map();
  for (const file of files) {
    const owner = file.split('/').slice(0, 2).join('/');
    remaining.set(owner, 1 + (remaining.get(owner) ?? 0));
  }
  t.diagnostic([...remaining].sort().map(([name,n]) => name + ' ' + n).join(', ') || 'No catalog scripts');
  const limit = new Map([
    ['worlds/city',27],
    ['worlds/moving-company',13],
  ]);
  for (const [owner,count] of remaining) {
    assert(count <= (limit.get(owner) ?? 0), 'New catalog JavaScript in ' + owner + '\n' +
      files.filter(path => path.startsWith(owner + '/')).join('\n'));
  }
});
// Follow relative modules, workers and classic scripts. External inputs in
// the pinned checkout and dependencies shared with other apps are separate.
function viewerScripts(root, scripts, seeds) {
  const paths = new Set(seeds.filter(file => scripts.has(file)));
  for (const file of paths) {
    const source = readFileSync(new URL(file,root),'utf8');
    for (const [,ref] of source.matchAll(/['"]((?:\.\.?\/)?[\w.\-/]+\.[cm]?js)(?:\?[^'"]*)?['"]/g)) {
      const path = posix.join(posix.dirname(file),ref);
      if (scripts.has(path)) paths.add(path);
    }
  }
  return paths;
}

test('session deployment excludes code specific to the original Ocean viewer', async t => {
  const viewer = new URL('../viewer/',import.meta.url);
  const files = new Set(scripts(viewer));
  const page = readFileSync(new URL('index.html',viewer),'utf8');
  const entries = [...page.matchAll(/<script[^>]*src="(?:\.\/)?([\w\-./]*?\.[cm]?js)(?:\?[^"]*)?"/g)].map(m=>m[1]);
  const original = viewerScripts(viewer,files,entries);
  const independent = viewerScripts(viewer,files,[
    'live-training-tasks.mjs','worlds/city/city.mjs','worlds/city/empty-entry.mjs',
    'setup.mjs','bevy-ocean.mjs','starter.mjs','placement-session.mjs','empty-world.mjs',
    'session-hud.mjs','scene-camera.mjs',
  ]);
  const exclusive = [...original].filter(f=>!independent.has(f) && !f.startsWith('vendor/'));
  const deployed = new Set(await sessionFiles(fileURLToPath(viewer)));
  for (const file of ['district-data.mjs','district-runtime.mjs','district-builder.mjs']) {
    assert(deployed.has(file), 'Missing district module ' + file);
  }
  t.diagnostic(exclusive.length + ' scripts reachable only from the original Ocean entry');
  assert(exclusive.length<=139,'Ocean-specific viewer dependencies grew to '+exclusive.length);
  assert.deepEqual(exclusive.filter(path=>deployed.has(path)),[]);
  assert.deepEqual([...deployed].filter(file=>/^(ocean-|harbor-|fleet-|race-|setup\.)/.test(file)),[]);
});
