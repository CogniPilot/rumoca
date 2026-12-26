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
export async function modelBytes(address, {signal, onProgress} = {}) {
  const url = new URL(address);
  if (libraryModel(url)) url.pathname += '.gz';
  const response = await fetch(url, {signal});
  if (!response.ok) throw Error(`The model ${address} could not be loaded (${response.status}).`);
  if (!libraryModel(address)) return response.arrayBuffer();
  let stream = response.body;
  const total = Number(response.headers.get('content-length'));
  if (onProgress && total > 0) {
    let received = 0;
    stream = stream.pipeThrough(new TransformStream({
      transform(chunk, controller) {
        received += chunk.byteLength;
        onProgress(Math.min(1, received / total));
        controller.enqueue(chunk);
      },
    }));
  }
  return new Response(stream.pipeThrough(new DecompressionStream('gzip'))).arrayBuffer();
}

// The parsed model at address, with loader (a GLTFLoader) or a new one.
export async function loadModel(address, loader = new GLTFLoader(), options) {
  if (!libraryModel(address)) return loader.loadAsync(String(address));
  return loader.parseAsync(await modelBytes(address, options), new URL('./', address).href);
}
