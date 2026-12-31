// Bake Ocean's procedural scenery for Bevy's native glTF loader.
import {mkdir, readFile, writeFile} from 'node:fs/promises';
import {createRequire} from 'node:module';
import {resolve} from 'node:path';
import {fileURLToPath} from 'node:url';
import {runCodegen} from './build-weather-runtime.mjs';

const [address, destination, executablePath, ...requestedAssets] = process.argv.slice(2);
if (!address || !destination) {
  throw Error('Usage: node packages/lab/bake-bevy-ocean.mjs OCEAN_URL OUTPUT_DIRECTORY [CHROMIUM] [--catalog | ASSET ...]');
}
const require = createRequire(import.meta.url);
const {chromium} = require('playwright-core');
const examples = resolve(require.resolve('three'), '../../examples/jsm');
const simplifier = resolve(require.resolve('meshoptimizer'), '../meshopt_simplifier.module.js');
const bake = fileURLToPath(new URL('./ocean-assets/bake.mjs', import.meta.url));
const entityPoses = {
  gull: 'HerringGull', manta: 'MantaRay', shark: 'GreatWhite', whale: 'Humpback',
  sloop: 'PilothouseSloop', submarine: 'Piccard', 'agibot-pose': 'AgibotA3Ultra',
};
const catalog = requestedAssets[0] === '--catalog';
if (catalog) runCodegen(['--authoring-only']);
const {skinSwimmer}=catalog ? await import('./ocean-assets/swimmer-rig.mjs') : {};
const {skinGull}=catalog ? await import('./ocean-assets/gull-rig.mjs') : {};
const output = resolve(destination);
await mkdir(output, {recursive: true});
const manifest = new URL('../../modelica/packs/RumPakStd/Worlds/Ocean/Resources/Visualization/manifest.json',import.meta.url);
if (!catalog) await writeFile(resolve(output,'manifest.json'),await readFile(manifest));
const browser = await chromium.launch({executablePath, args: ['--use-angle=gl','--disable-dev-shm-usage','--mute-audio']});
try {
  const page = await browser.newPage({viewport: {width: 1280,height: 800}});
  page.on('pageerror', error => console.error(error.message));
  page.on('console', message => {
    if (message.type() === 'error') console.error(message.text());
  });
  await page.route('**/__ocean-bake/**', async route => {
    const path = new URL(route.request().url()).pathname.split('/__ocean-bake/')[1];
    if (!['bake.mjs','simplifier.mjs','exporters/GLTFExporter.js','utils/TextureUtils.js','utils/BufferGeometryUtils.js'].includes(path)) {
      return route.abort();
    }
    const file = {'bake.mjs':bake,'simplifier.mjs':simplifier}[path] ?? resolve(examples, path);
    const source = await readFile(file, 'utf8');
    const vendor = path === 'bake.mjs' ? '../vendor/three.module.mjs' : '../../vendor/three.module.mjs';
    await route.fulfill({contentType:'text/javascript',body:source.replace(/(['"])three\1/g, JSON.stringify(vendor))});
  });
  const url = new URL(address);
  for (const [key,value] of Object.entries({oceanBake:'1',renderer:'three',gui:'html',control:'whaler',view:'cove',quality:'balanced'})) {
    url.searchParams.set(key, value);
  }
  const start = requestedAssets.includes('race-start') && JSON.parse(await readFile(new URL(
    '../../modelica/packs/RumPakStd/Worlds/Ocean/model.json',import.meta.url),'utf8'))
    .spawnPoints.find(p=>p.id==='committee-pad');
  const assets=catalog ? Object.keys(entityPoses) : requestedAssets.length ? requestedAssets : ['harbor','whaler','mark','committee','agibot','contacts'];
  const poses = [...Object.keys(entityPoses),'onrt'];
  const standalone = assets.every(name => poses.includes(name));
  if (standalone) {
    // The rigs only need a document for decoding images and exporting glTF.
    await page.route(url.href, route => route.fulfill({contentType:'text/html',
      body:'<!doctype html><script src="./propulsion.js"></script><script src="./subsea-materials.js"></script><script src="./vehicle.js"></script>'}));
  }
  await page.goto(url.href, {waitUntil: 'domcontentloaded'});
  if (!standalone) await page.waitForFunction(() => typeof window.oceanBakeScene === 'function',
    undefined, {timeout: 180000});
  for (const asset of assets) {
    if(asset==='contacts'){
      const contacts=await page.evaluate(()=>window.oceanBakeScene('contacts'));
      await writeFile(resolve(output,'contacts.json'),JSON.stringify(contacts));
      continue;
    }
    const download = page.waitForEvent('download',{timeout: 180000});
    const capture = page.evaluate(async ({asset, pose, start}) => {
      const {sceneGlb} = await import('./__ocean-bake/bake.mjs');
      let sources;
      if(asset==='agibot'){
        const [T,{loadAgibotModel}]=await Promise.all([import('./vendor/three.module.mjs'),import('./agibot-preview.mjs')]);
        const model=await loadAgibotModel(T,new AbortController().signal,{walking:true});
        sources=model.bodies.map(body=>({roots:[body],origin:body}));
      } else if (pose) {
        const T = await import('./vendor/three.module.mjs');
        const manager = T.DefaultLoadingManager;
        const ready = new Promise((resolve,reject) => {
          manager.onLoad = resolve;
          manager.onError = file => reject(Error('Missing rig resource ' + file));
        });
        manager.itemStart(asset);
        let group;
        if (asset === 'sloop') {
          const {initialSailingRig} = await import('./training-fleet-view.mjs');
          group = (await initialSailingRig(T, false)).boat.group;
        } else if (asset === 'agibot-pose') {
          const {openAgibotPreview} = await import('./agibot-preview.mjs');
          ({group} = await openAgibotPreview(T, new T.Scene(), [0,0,0], new AbortController().signal));
        } else {
          const {loadTrainingRig} = await import('./training-model-rig.mjs');
          const rig = await loadTrainingRig(T, asset);
          if (asset === 'gull') rig.pose([9,0,0,0], 0, [0,0,3]);
          group = rig.group;
        }
        manager.itemEnd(asset);
        await ready;
        if (asset === 'agibot-pose') group.position.z -= new T.Box3().setFromObject(group,true).min.z;
        sources = [{roots:[group],samplePose:true}];
      } else if (asset === 'race-start') {
        const {origin} = await window.oceanBakeScene('committee');
        const hull = origin.clone();
        hull.rotation.set(0,0,start.heading);
        const pad = hull.getObjectByName('Helipad marking');
        hull.position.fromArray(start.positionENU).sub(pad.position.clone().applyQuaternion(hull.quaternion));
        sources = [{roots:[hull]}];
      } else sources=[await window.oceanBakeScene(asset)];
      const textures = new Set();
      for (const {roots} of sources) for (const root of roots) root?.traverseVisible(node => {
        for (const mat of [node.material].flat()) {
          if (!mat) continue;
          for (const value of Object.values(mat)) {
            if (value?.image?.decode) textures.add(value.image);
          }
        }
      });
      await Promise.all(Array.from(textures, image => image.decode()));
      const {bytes,...statistics} = await sceneGlb(sources, ['harbor','race-start'].includes(asset) ? 512 : 1024);
      if (!statistics.triangles) throw Error('No visible geometry for ' + asset);
      const url = URL.createObjectURL(new Blob([bytes], {type:'model/gltf-binary'}));
      const link = document.createElement('a');
      link.href = url;
      link.download = asset + '.glb';
      link.click();
      setTimeout(() => URL.revokeObjectURL(url), 3000);
      return {...statistics, bytes:bytes.byteLength};
    }, {asset,pose:poses.includes(asset), start});
    const [file, statistics] = await Promise.all([download,capture]);
    if (catalog) {
      const entity = entityPoses[asset];
      const dir = resolve(output, 'Entities', entity, 'Resources/Visualization');
      await mkdir(dir, {recursive: true});
      if (asset === 'agibot-pose') {
        const license = await page.request.get(new URL('./agibot-preview/LICENSE.txt', url).href);
        if (!license.ok()) throw Error('Missing AgiBot mesh license');
        await writeFile(resolve(dir, 'LICENSE.txt'), await license.body());
      }
      const model = resolve(dir, entity + '.glb');
      await file.saveAs(model);
      if (asset==='gull') skinGull(model);
      else skinSwimmer(model,asset);
    } else await file.saveAs(resolve(output, asset + '.glb'));
    console.log(asset, statistics);
  }
} finally {
  await browser.close();
}
