import {GLTFLoader} from './vendor/gltf-loader.mjs';

// The library publishes each 3D model only gzip-compressed, as x.glb.gz
// (packages/model-browser/build.mjs), and leaves the textures beside it plain.
// A library model is fetched packed and unpacked here, and its textures are
// found beside it; any other model is loaded as it is.
export function libraryModel(address) {
  const url = new URL(address);
  return url.pathname.includes('/library/models/') && url.pathname.endsWith('.glb');
}

// The bytes of a model at address: a library model's from its x.glb.gz.
export async function modelBytes(address, {signal} = {}) {
  const url = new URL(address);
  if (libraryModel(url)) url.pathname += '.gz';
  const response = await fetch(url, {signal});
  if (!response.ok) throw Error(`The model ${address} could not be loaded (${response.status}).`);
  if (!libraryModel(address)) return response.arrayBuffer();
  return new Response(response.body.pipeThrough(new DecompressionStream('gzip'))).arrayBuffer();
}

// The parsed model at address, with loader (a GLTFLoader) or a new one.
export async function loadModel(address, loader = new GLTFLoader(), options) {
  if (!libraryModel(address)) return loader.loadAsync(String(address));
  return loader.parseAsync(await modelBytes(address, options), new URL('./', address).href);
}
