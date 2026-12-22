// Bake Ocean's procedural scenery for Bevy's native glTF loader.
import {mkdir, readFile, writeFile} from 'node:fs/promises';
import {createRequire} from 'node:module';
import {resolve} from 'node:path';
import {fileURLToPath} from 'node:url';

const [address, destination, executablePath, ...requestedAssets] = process.argv.slice(2);
if (!address || !destination) {
  throw Error('Usage: node packages/sim/bake-bevy-ocean.mjs OCEAN_URL OUTPUT_DIRECTORY [CHROMIUM]');
}
const require = createRequire(import.meta.url);
const {chromium} = require('playwright-core');
const examples = resolve(require.resolve('three'), '../../examples/jsm');
const simplifier = resolve(require.resolve('meshoptimizer'), '../meshopt_simplifier.module.js');
const bake = fileURLToPath(new URL('./ocean-assets/bake.mjs', import.meta.url));
const output = resolve(destination);
await mkdir(output, {recursive: true});
const manifest = new URL('../../modelica/packs/RumPakStd/Worlds/Outdoor/Ocean/Resources/Visualization/manifest.json',import.meta.url);
await writeFile(resolve(output,'manifest.json'),await readFile(manifest));
const browser = await chromium.launch({executablePath, args: ['--use-angle=gl','--disable-dev-shm-usage','--mute-audio']});
try {
  const page = await browser.newPage({viewport: {width: 1280,height: 800}});
  page.on('pageerror', error => console.error(error.message));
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
  await page.goto(url.href, {waitUntil: 'domcontentloaded'});
  await page.waitForFunction(() => document.querySelector('#startupScreen')?.hidden && window.oceanBakeScene,
    undefined, {timeout: 90000});
  const assets=requestedAssets.length ? requestedAssets : ['harbor','whaler','mark','committee','agibot','contacts'];
  for (const asset of assets) {
    if(asset==='contacts'){
      const contacts=await page.evaluate(()=>window.oceanBakeScene('contacts'));
      await writeFile(resolve(output,'contacts.json'),JSON.stringify(contacts));
      continue;
    }
    const download = page.waitForEvent('download',{timeout: 180000});
    const capture = page.evaluate(async asset => {
      const {sceneGlb} = await import('./__ocean-bake/bake.mjs');
      let sources;
      if(asset==='agibot'){
        const [T,{loadAgibotModel}]=await Promise.all([import('./vendor/three.module.mjs'),import('./agibot-preview.mjs')]);
        const model=await loadAgibotModel(T,new AbortController().signal,{walking:true});
        sources=model.bodies.map(body=>({roots:[body],origin:body}));
      }else sources=[await window.oceanBakeScene(asset)];
      const {bytes,...statistics} = await sceneGlb(sources);
      const url = URL.createObjectURL(new Blob([bytes], {type:'model/gltf-binary'}));
      const link = document.createElement('a');
      link.href = url;
      link.download = asset + '.glb';
      link.click();
      setTimeout(() => URL.revokeObjectURL(url), 3000);
      return {...statistics, bytes:bytes.byteLength};
    }, asset);
    const [file, statistics] = await Promise.all([download,capture]);
    await file.saveAs(resolve(output, asset+'.glb'));
    console.log(asset, statistics);
  }
} finally {
  await browser.close();
}
