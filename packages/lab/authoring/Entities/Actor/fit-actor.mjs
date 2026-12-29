// Bake Modelica's fitted, standing wardrobe for hosts without the character editor.
import {createRequire} from 'node:module';
import {fileURLToPath} from 'node:url';
import {Asset} from './gltf-source.mjs';

const [site] = process.argv.slice(2);
if (!site) throw Error('Provide the staged simulator URL with Character Studio.');
const {chromium} = createRequire(import.meta.url)(process.env.PLAYWRIGHT_MODULE ?? 'playwright-core');
const browser = await chromium.launch({executablePath:process.env.PLAYWRIGHT_CHROMIUM_EXECUTABLE,args:['--mute-audio']});

async function fit() {
  const {fittedWardrobe} = await import('./actor-studio/world-actor.mjs');
  const model = await fittedWardrobe(new AbortController().signal);
  const texture = (image, alpha) => {
    if (!image) return null;
    const canvas = document.createElement('canvas');
    const scale = Math.min(1, 512 / Math.max(image.width,image.height));
    canvas.width = Math.round(image.width * scale);
    canvas.height = Math.round(image.height * scale);
    const ctx = canvas.getContext('2d');
    ctx.imageSmoothingQuality = 'high';
    ctx.drawImage(image,0,0,canvas.width,canvas.height);
    return canvas.toDataURL(alpha ? 'image/png' : 'image/jpeg',.9);
  };
  return model.children.map(mesh => {
    const {name,visible,geometry,material} = mesh;
    const {position,normal,uv} = geometry.attributes;
    const image = texture(material.map?.image, material.alphaTest > 0 || material.transparent);
    return {name,visible,material:material.name,image,color:material.color.toArray(),
      matrix:mesh.matrix.toArray(),position:[...position.array],normal:[...normal.array],
      uv:uv && [...uv.array],indices:[...geometry.index.array]};
  });
}

async function capture() {
  const page = await browser.newPage();
  const location = new URL('fit-actor.html',site).href;
  await page.route(location, route=>route.fulfill({contentType:'text/html',body:'<!doctype html>'}));
  await page.goto(location);
  return page.evaluate(fit);
}

const path = name => fileURLToPath(new URL('../../../../../modelica/packs/RumPakStd/Entities/Actor/Resources/Visualization/Momentum/' + name + '.glb',import.meta.url));
const {doc} = new Asset(path('Person'));
const out = Asset.empty();
delete out.doc.skins;
const wardrobe = {name:'Wardrobe',nodes:[]};
out.doc.scenes.push(wardrobe);

function surface({name,visible,material,image,color,matrix,position,normal,uv,indices}) {
  const source = structuredClone(doc.materials.find(m=>m.name===material));
  delete source.extras;
  const pbr = source.pbrMetallicRoughness;
  pbr.baseColorFactor = [...color,1];
  if (image) {
    const [header,content] = image.split(',');
    const bufferView = out.view(Buffer.from(content,'base64'));
    const mimeType = header.slice(5,-7);
    const source = out.doc.images.push({bufferView,mimeType})-1;
    pbr.baseColorTexture = {index:out.doc.textures.push({source})-1};
  } else delete pbr.baseColorTexture;
  const attributes = {POSITION:out.add(position,'VEC3',5126,true),NORMAL:out.add(normal,'VEC3')};
  if (uv) attributes.TEXCOORD_0 = out.add(uv,'VEC2');
  const primitive = {attributes,indices:out.add(indices,'SCALAR',5123),material:out.doc.materials.push(source)-1};
  const mesh = out.doc.meshes.push({name,primitives:[primitive]})-1;
  const node = out.nodes.push({mesh,name,matrix})-1;
  if (visible) out.doc.scenes[0].nodes.push(out.nodes.push({mesh,name:'Preview_' + name,matrix})-1);
  wardrobe.nodes.push(node);
}

try {
  const meshes = await capture();
  if (meshes.length !== doc.meshes.length) throw Error('Missing wardrobe surfaces.');
  for (const mesh of meshes) surface(mesh);
  out.save(path('Standing'));
} finally {
  await browser.close();
}
