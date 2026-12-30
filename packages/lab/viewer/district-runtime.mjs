import {resourceDigest} from './district-data.mjs';

// The same worker retains the model across changes of cell and LOD.
export function districtRuntime(assetUrl, model, lifetime, map = {}) {
  const source = {
    module: assetUrl('city_builder.js').href,
    binary: assetUrl('city_builder_bg.wasm').href,
    weights: assetUrl(model).href,
    binaryDigest: resourceDigest(map, 'city_builder_bg.wasm'),
    modelDigest: resourceDigest(map, model),
  };
  const pending = new Map();
  let worker, sequence = 0;
  function close(error) {
    worker?.terminate();
    worker = undefined;
    for (const finish of pending.values()) finish({error});
  }
  lifetime.addEventListener('abort', () => close(lifetime.reason), {once:true});
  function start() {
    const instance = new Worker(new URL('./district-builder.mjs', import.meta.url), {type:'module'});
    instance.onmessage = ({data}) => pending.get(data.id)?.(data);
    instance.onerror = instance.onmessageerror = event => {
      if (worker === instance) close(Error(event.message || 'Invalid district worker message'));
    };
    return instance;
  }
  return function build(recipe, level, signal, focus) {
    lifetime.throwIfAborted();
    signal.throwIfAborted();
    // The greenery response already carries the ground samples and lawn
    // runs. Only remote recipes need another fetch in the worker.
    const inline = level === 'lawn' && recipe instanceof Uint8Array;
    const digest = inline ? undefined : resourceDigest(map, recipe);
    worker ??= start();
    return new Promise((resolve, reject) => {
      const id = ++sequence, address = inline ? recipe : assetUrl(recipe).href;
      function abort() {
        finish({error:signal.reason});
        send({id, cancel:true});
      }
      function send(message) {
        try { worker.postMessage(message); }
        catch (error) { finish({error}); }
      }
      function finish({mesh,error}) {
        if (!pending.delete(id)) return;
        signal.removeEventListener('abort', abort);
        if (mesh) resolve(mesh.buffer);
        else reject(error);
      }
      pending.set(id, finish);
      signal.addEventListener('abort', abort, {once:true});
      send({id, recipe:address, digest, near:level === 'near', roads:level === 'roads', overview:level === 'overview', focus, source});
    });
  };
}
