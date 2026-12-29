export function writeOceanWaveInputs(data, {waves, bed, eyeHeight, waveTime, breakers, moonlight = 1}) {
  data[39] = waves?.blend ?? 0;
  data.fill(0, 40, 46);
  waves?.swell.toArray(data, 40);
  waves?.center.toArray(data, 44);
  data[46] = Number(Boolean(waves?.tile));
  data[47] = waveTime;
  data.fill(0, 48, 55);
  bed?.bounds.toArray(data, 48);
  data[55] = Math.max(0, -eyeHeight);
  data.fill(0, 56, 104);
  if (waves) {
    data[52] = Math.cos(waves.bearing);
    data[53] = Math.sin(waves.bearing);
    data[54] = waves.wind;
    data.set(waves.shortModes, 56);
  }
  data.set([waves?.drift?.x ?? 0, waves?.drift?.y ?? 0, waves?.period ?? 0, waves?.spectrumBlend ?? 0], 128);
  data.set([waves?.boat?.x ?? 0, waves?.boat?.y ?? 0, waves?.boat?.z ?? 0, waves?.bowLength ?? 1], 132);
  data.set([waves?.wakeAvailable ?? 0, waves?.hullSpectrumOnly ?? 0, waves?.bowAvailable ?? 0, Number(Boolean(breakers))], 136);
  data.fill(0, 140, 144);
  waves?.sternRegion?.toArray(data, 140);
  data[144] = moonlight;
  data[145] = eyeHeight;
  data.fill(0, 146, 148);
  waves?.bowOrigin?.toArray(data, 146);
}

export function oceanWaveTextures(device) {
  const repeated = device.createSampler({addressModeU: 'repeat', addressModeV: 'repeat', minFilter: 'linear', magFilter: 'linear'});
  const clamped = device.createSampler({minFilter: 'linear', magFilter: 'linear'});
  const textures = new Map();
  let revision = 0;
  function upload(binding, source) {
    const {width = 1, height = 1, data} = source?.image ?? {};
    let prior = textures.get(binding);
    if (!prior || width !== prior.width || height !== prior.height) {
      prior?.texture.destroy();
      const texture = device.createTexture({size: [width, height], format: 'rgba8unorm',
        usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST});
      prior = {texture, view: texture.createView(), width, height};
      textures.set(binding, prior);
      revision++;
    }
    if (data && (prior.source !== source || prior.version !== source.version)) {
      device.queue.writeTexture({texture: prior.texture}, data, {bytesPerRow: 4 * width}, [width, height]);
      prior.source = source;
      prior.version = source.version;
    }
  }
  return {
    update(waves, bed, stern = false) {
      upload(1, waves?.tile);
      upload(3, bed?.texture);
      upload(9, waves?.period > 0 ? waves.spectrum : undefined);
      upload(10, waves?.wakeAvailable ? waves.incident : undefined);
      upload(12, waves?.bowAvailable ? waves.bow : undefined);
      if (stern) upload(11, waves?.sternRegion?.z > 0 ? waves.sternFoam : undefined);
      return revision;
    },
    entries() {
      return [{binding: 2, resource: repeated}, {binding: 4, resource: clamped},
        ...Array.from(textures, ([binding, {view}]) => ({binding, resource: view}))];
    },
  };
}

// WaterBindings.wgsl and OceanWaterMaterial share this uniform. The player
// packs jet triples tightly while each GPU uniform row occupies a full vec4.
const gridSize = 32 * 32;
const basisOffset = 16 + gridSize, jetsOffset = basisOffset + 24;
const tracksOffset = jetsOffset + 8 * 4, releaseSize = tracksOffset + 48 * 4;

export function packWaterRelease({surface, sun}, data = new Float32Array(releaseSize)) {
  data.fill(0);
  if (!(surface?.spacing > 0)) return data;
  sun?.toArray(data);
  surface.wind.toArray(data, 4);
  data[6] = 1;
  data[7] = surface.time ?? 0;
  data[8] = surface.tide;
  data[9] = surface.spacing;
  surface.swell.toArray(data, 12);
  data.set(surface.incident.image.data, 16);
  const release = surface.release;
  if (release) {
    data.set(release.subarray(0, 24), basisOffset);
    for (let i = 0; i < 8; i++) {
      const from = 24 + 3*i;
      data.set(release.subarray(from, from + 3), jetsOffset + 4*i);
    }
    data.set(release.subarray(48), tracksOffset);
  }
  return data;
}

export async function waterRelease(device, signal) {
  const url = new URL('./assets/modelica-render/WaterBindings.wgsl', import.meta.url);
  const response = await fetch(url, {signal});
  if (!response.ok) throw Error('The Modelica water bindings are unavailable.');
  const data = new Float32Array(releaseSize);
  const buffer = device.createBuffer({label:'Water', size:data.byteLength,
    usage:GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST});
  return {
    source:await response.text(),
    resource:{buffer},
    get spray() { return data[basisOffset + 7] > 0; },
    update(frame) {
      if (!frame.surface && !data[9]) return;
      device.queue.writeBuffer(buffer, 0, packWaterRelease(frame, data));
    },
  };
}

// Adapt the Y-up scene to the ENU camera and RGBA8 incident grid used by
// both WebGPU water passes. The session has already interpolated the tile.
export function packIncidentGrid(heights, bytes) {
  for (let i = 0; i < heights.length; i++) {
    const code = Math.round(Math.min(1, Math.max(0, heights[i]/16 + .5)) * 65535);
    bytes[4*i] = bytes[4*i+2] = code >> 8;
    bytes[4*i+1] = bytes[4*i+3] = code & 255;
  }
}

export function placedWaterView(T, waterEyeHeight) {
  const swellState = new Float32Array(4);
  const rotation = new T.Quaternion().setFromAxisAngle(new T.Vector3(1,0,0), Math.PI/2);
  const original = new T.Quaternion();
  const eye = new T.PerspectiveCamera();
  const tile = {image:{width:32, height:32, data:new Uint8Array(32*32*4)}, version:-1};
  const waves = {tile, center:new T.Vector2(), shortModes:new Float32Array(48)};
  return (renderer, scene, camera, sky, surface) => {
    const {tide, swell, incident, wind} = surface;
    if (tile.version !== incident.version) {
      packIncidentGrid(incident.image.data, tile.image.data);
      tile.version = incident.version;
    }
    waves.swell = swell;
    waves.wind = wind.length();
    waves.bearing = Math.atan2(wind.y, wind.x);
    eye.copy(camera, false);
    camera.updateWorldMatrix(true, false);
    camera.matrixWorld.decompose(eye.position, eye.quaternion, eye.scale);
    eye.position.applyQuaternion(rotation);
    eye.quaternion.premultiply(rotation);
    eye.updateMatrixWorld();
    const eyeHeight = waterEyeHeight(eye.position.x, eye.position.y, eye.position.z,
      tide, surface.spacing, swell.toArray(swellState), incident.image.data);
    if (!Number.isFinite(eyeHeight)) throw new Error('Invalid water surface at camera');
    const world = {...sky, yUp:false, tide, waves, surface, eyeHeight,
      waveTime:surface.time ?? sky.waveTime ?? sky.simulationTime ?? 0,
      water:{swell,center:waves.center,wind:waves.wind,reflections:true},
      reflectionScale:.5, refractionScale:.5};
    original.copy(scene.quaternion);
    try {
      scene.quaternion.premultiply(rotation);
      scene.updateMatrixWorld();
      return renderer.render(scene, eye, world);
    } finally {
      scene.quaternion.copy(original);
      scene.updateMatrixWorld();
    }
  };
}
