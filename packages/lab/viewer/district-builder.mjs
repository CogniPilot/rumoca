import {readPacked, recipeReader} from './district-data.mjs';

// Keep 64-bit parcel identities in the recipe bytes until they reach Rust.
let runtime;
const readRecipe = recipeReader();
const requests = new Map();

async function open({module, binary, weights, binaryDigest, modelDigest}) {
  const [api, wasm, model] = await Promise.all([
    import(module), readPacked(binary, undefined, binaryDigest), readPacked(weights, undefined, modelDigest),
  ]);
  await api.default({module_or_path: wasm});
  return new api.CityBuilder(model);
}

self.onmessage = async ({data}) => {
  const {id, cancel, recipe, near, source} = data;
  if (cancel) {
    requests.get(id)?.abort();
    return;
  }
  const controller = new AbortController();
  requests.set(id, controller);
  try {
    runtime ??= open(source).catch(error => { runtime = undefined; throw error; });
    const lawn = recipe instanceof Uint8Array;
    const [city, bytes] = await Promise.all([runtime, lawn ? recipe : readRecipe(recipe, controller.signal, data.digest)]);
    controller.signal.throwIfAborted();
    const mesh = lawn ? city.generate_lawn(bytes) :
      data.overview ? city.generate_roads(bytes, false) :
      data.roads ? city.generate_streets(bytes) :
      data.focus ? city.generate_near(bytes, ...data.focus) : city.generate(bytes, near);
    self.postMessage({id, mesh}, [mesh.buffer]);
  } catch (error) {
    if (!controller.signal.aborted) self.postMessage({id, error:String(error)});
  } finally {
    requests.delete(id);
  }
};
