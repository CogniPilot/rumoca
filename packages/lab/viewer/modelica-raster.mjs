import {labRuntime} from './modelica-gltf.mjs';
import {requestAdapter} from './frame-queue.mjs';
import {flightDraws} from './match-particles.mjs';
import {writeSurface,earthBindings,loadEarthShader} from './modelica-earth.mjs';
// The renderer consumes asset objects and poses from the scene. WebGPU owns the draw and
// Rumoca's generated Modelica function evaluates each shaded sample.
import {BackSide, Color, FrontSide, Frustum, Matrix3, Matrix4, SRGBColorSpace, Vector3, sceneKit} from './frames.mjs';
import {modelicaDiagnostics} from './modelica-diagnostics.mjs';
import {modelicaMeshBuffers} from './modelica-mesh-buffers.mjs';
import {presentedGeometry} from './presented-geometry.mjs';
import {displayPass, modelicaColorTextures, modelicaTextureAddress, modelicaTextureSamplers} from './modelica-textures.mjs';
import {modelicaShadows} from './modelica-shadows.mjs';
import {modelicaReflections, writeRasterCamera} from './modelica-reflections.mjs';
import {modelicaWaterTarget} from './modelica-water-target.mjs';
import {modelicaSpray} from './modelica-spray.mjs';
import {waterRelease} from './modelica-wave-field.mjs';

function upload(device, data, kind) {
  const buffer = device.createBuffer({size: data.byteLength, usage: kind | GPUBufferUsage.COPY_DST});
  device.queue.writeBuffer(buffer, 0, data);
  return buffer;
}

// Storage-array stride of the WGSL Object, including the final alignment padding.
const objectFloats = 56;

function materialValues(material) {
  const {color, emissive, emissiveIntensity, alphaTest, opacity, vertexColors} = material;
  const {terrainTextures, surfaceAppearance} = material.userData;
  const {print, wovenFabric} = surfaceAppearance ?? {};
  return [color?.r, color?.g, color?.b, emissive?.r, emissive?.g, emissive?.b,
    emissiveIntensity, alphaTest, opacity, vertexColors, material.metalness, material.roughness, material.transparent, terrainTextures?.ready.value, wovenFabric, material.bumpMap?.image, material.bumpScale,
    material.normalMap?.image, material.normalScale?.x, material.normalScale?.y, material.side, ...(print?.uv ?? [])];
}

// A single WASM transfer per list. The padded normal columns and the low
// components of translation land in the same fields as the Three adapter.
function transformRows(stream) {
  const stride = 32;
  let values = new Float32Array(0), at = 0;
  return {
    receive(count) {
      const size = stride * count;
      if (size > values.length) values = new Float32Array(2 * size);
      if (size) stream.flush(values.subarray(0, size));
      at = 0;
    },
    write(world, data, offset) {
      for (let i = 0; i < 28; i++) data[offset + i] = values[at + i];
      data[offset + 46] = values[at + 28];
      for (let i = 0; i < 3; i++) data[offset + 52 + i] = values[at + 29 + i];
      at += stride;
    },
  };
}

function rasterTransforms(signal) {
  if (!sceneKit.native) {
    const normal = new Matrix3();
    return {write: (world, data, at) => writeThreeTransform(world, data, at, normal)};
  }
  const stream = new sceneKit.native.RasterTransforms();
  signal?.addEventListener('abort', () => stream.free(), {once: true});
  const worlds = transformRows(stream), batch = transformRows(stream);
  return {
    write: worlds.write,
    collect(draws) {
      let count = 0;
      for (const {object} of draws) {
        if (object.isInstancedMesh) continue;
        stream.push(object.matrixWorld);
        count++;
      }
      worlds.receive(count);
    },
    instances(object, count) {
      stream.instances(object.matrixWorld, object.instanceMatrix.array.subarray(0, 16 * count));
      batch.receive(count);
      return batch.write;
    },
  };
}

function writeThreeTransform(world, data, at, normalTransform) {
  const matrix = world.elements;
  data.set(matrix, at);
  for (let i = 0; i < 3; i++) data[at + 52 + i] = matrix[12 + i] - data[at + 12 + i];
  const normal = normalTransform.getNormalMatrix(world).elements;
  for (let column = 0; column < 3; column++) {
    for (let row = 0; row < 3; row++) data[at + 16 + 4 * column + row] = normal[3 * column + row];
  }
  data[at + 46] = world.determinant() < 0 ? -1 : 1;
}

function writeObject(world, material, data, at, writeTransform, tint, receiveShadow) {
  writeTransform(world, data, at);
  data[at + 28] = (material.color?.r ?? 1) * tint.r;
  data[at + 29] = (material.color?.g ?? 1) * tint.g;
  data[at + 30] = (material.color?.b ?? 1) * tint.b;
  data[at + 31] = material.opacity ?? 1;
  writeSurface(data,at+48,material);
  data[at + 32] = material.isMeshBasicMaterial ? -1 : 0;
  data[at + 33] = Math.max(material.alphaTest ?? 0, .005);
  data[at + 34] = Number(material.vertexColors ?? false);
  data[at + 35] = material.userData?.terrainTextures?.ready.value ?? 0;
  data.fill(0, at + 36, at + 40);
  const appearance = material.userData.surfaceAppearance;
  if (appearance?.print) data.set(appearance.print.uv, at + 36);
  data[at + 40] = Number(Boolean(appearance?.wovenFabric));
  data[at + 41] = Number(Boolean(receiveShadow));
  data[at + 42] = material.bumpMap?.image && !appearance?.wovenFabric ? material.bumpScale : 0;
  const side = material.side === FrontSide ? 1 : material.side === BackSide ? -1 : 0;
  data[at + 43] = side;
  data[at + 44] = material.normalMap?.image ? material.normalScale.x : 0;
  data[at + 45] = material.normalMap?.image ? material.normalScale.y : 0;
}

// Transfer scene attributes together. Rust projects the lamp records into the GPU frame.
function lightSources() {
  const point = new Vector3(), stride = 14;
  let values = new Float64Array(16 * stride), at = 0;
  function append(light) {
    if (at === values.length) {
      const grown = new Float64Array(2 * values.length);
      grown.set(values);
      values = grown;
    }
    if (light) {
      light.getWorldPosition(point).toArray(values, at);
      light.target?.getWorldPosition(point);
      point.toArray(values, at + 3);
      values[at + 6] = light.intensity;
      values[at + 7] = light.distance ?? 0;
      values[at + 8] = light.angle ?? 0;
      values[at + 9] = Number(Boolean(light.target));
      values[at + 10] = Number(light.visible !== false);
      light.color.toArray(values, at + 11);
    } else values.fill(0, at, at + stride);
    at += stride;
  }
  return {
    begin(lights, beacon) {
      at = 0;
      append(lights[0]);
      append(lights[1]);
      append(beacon);
    },
    append,
    records: () => values.subarray(0, at),
  };
}

async function createEarthPass(device, format, sampleCount, signal) {
  const shader = await loadEarthShader(signal,['earth',sampleCount>1?'EarthDepthMsaa':'EarthDepth']);
  const module = device.createShaderModule({label:'Earth atmosphere',
    code:shader});
  const blend = {srcFactor:'one', dstFactor:'one-minus-src-alpha'};
  const pipeline = await device.createRenderPipelineAsync({
    layout:'auto', vertex:{module,entryPoint:'earth_triangle'},
    fragment:{module,entryPoint:'earth_pixel',targets:[{format,blend:{color:blend,alpha:blend}}]},
    multisample:{count:sampleCount},
  });
  const bindings=await earthBindings(device,pipeline,signal,0);
  const data=new Float32Array(36);
  const buffer=device.createBuffer({size:data.byteLength,usage:GPUBufferUsage.UNIFORM|GPUBufferUsage.COPY_DST});
  let previous, lens;
  return (encoder,scene,camera,frame,color,depth,width,height)=>{
    if(previous!==depth){
      previous=depth;
      lens=device.createBindGroup({layout:pipeline.getBindGroupLayout(1),
        entries:[{binding:0,resource:{buffer}},{binding:1,resource:depth}]});
    }
    camera.matrixWorld.toArray(data,0);
    camera.projectionMatrixInverse.toArray(data,16);
    data.set([camera.near,camera.far],32);
    device.queue.writeBuffer(buffer,0,data);
    const earth=bindings(encoder,scene,camera,frame,width,height);
    const pass=encoder.beginRenderPass({colorAttachments:[{view:color,loadOp:'load',storeOp:'store'}]});
    pass.setPipeline(pipeline);
    pass.setBindGroup(0,earth);
    pass.setBindGroup(1,lens);
    pass.draw(3);
    pass.end();
  };
}

export async function createModelicaRaster(canvas, {up = [0, 1, 0], ocean = false, signal, sampleCount = 1, output} = {}) {
  const shaderUrl = new URL('./assets/modelica-render/surface.wgsl', import.meta.url);
  const requests = [labRuntime(), output ? null : requestAdapter(), fetch(shaderUrl, {signal}),
    fetch(new URL('./assets/modelica-render/RasterBindings.wgsl', import.meta.url), {signal}),
    fetch(new URL('./assets/modelica-render/earth.wgsl',import.meta.url),{signal})];
  if (ocean) requests.push(fetch(new URL('./assets/modelica-render/OceanView.wgsl', import.meta.url), {signal}));
  const [{rasterProjection, rasterLighting, rasterLamps}, adapter, response, bindings, materials, oceanResponse] = await Promise.all(requests);
  if (!output && !adapter) throw new Error('The Modelica renderer needs WebGPU. Select Three.js on this device.');
  if (!response.ok || !bindings.ok || !materials.ok || (ocean && !oceanResponse?.ok)) throw new Error('The Modelica shader is unavailable.');
  const device = output?.device ?? await adapter.requestDevice();
  if (!output) device.addEventListener('uncapturederror', event => console.error('Modelica WebGPU:', event.error.message));
  if (signal?.aborted) {
    if (!output) device.destroy();
    throw signal.reason;
  }
  const context = output ? undefined : canvas.getContext('webgpu');
  const format = output?.texture.format ?? navigator.gpu.getPreferredCanvasFormat();
  context?.configure({device, format, alphaMode: 'premultiplied', usage: GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.COPY_SRC});
  if (!output) signal?.addEventListener('abort', () => device.destroy(), {once: true});
  const [earth,raster,release] = await Promise.all([materials.text(),bindings.text(), ocean && waterRelease(device, signal)]);
  const module = device.createShaderModule({code: await response.text() + earth + raster});
  const visibility = GPUShaderStage.VERTEX | GPUShaderStage.FRAGMENT;
  const objectBindings = [
    {binding: 0, visibility, buffer: {type: 'uniform'}},
    {binding: 1, visibility, buffer: {type: 'read-only-storage'}},
  ];
  const shadowFrameLayout = device.createBindGroupLayout({entries: objectBindings});
  const frameLayout = device.createBindGroupLayout({entries: [...objectBindings,
    {binding: 2, visibility: GPUShaderStage.FRAGMENT, texture: {sampleType: 'depth'}},
    {binding: 3, visibility: GPUShaderStage.FRAGMENT, sampler: {type: 'comparison'}},
  ]});
  const fragmentVisibility = GPUShaderStage.FRAGMENT;
  const textureLayout = device.createBindGroupLayout({entries: [
    {binding: 0, visibility: fragmentVisibility, texture: {}},
    {binding: 1, visibility: fragmentVisibility, sampler: {}},
    {binding: 2, visibility: fragmentVisibility, texture: {}},
    {binding: 3, visibility: fragmentVisibility, texture: {}},
    {binding: 4, visibility: fragmentVisibility, texture: {}},
  ]});
  const layout = device.createPipelineLayout({bindGroupLayouts: [frameLayout, textureLayout]});
  const makePipeline = (depthWriteEnabled, samples = sampleCount) => device.createRenderPipelineAsync({
    layout,
    vertex: {module, entryPoint: 'vertex', buffers: [{arrayStride: 44, attributes: [
      {shaderLocation: 0, offset: 0, format: 'float32x3'},
      {shaderLocation: 1, offset: 12, format: 'float32x3'},
      {shaderLocation: 2, offset: 24, format: 'float32x2'},
      {shaderLocation: 3, offset: 32, format: 'float32x3'},
    ]}]},
    fragment: {module, entryPoint: 'fragment', targets: [{format, blend: {
      color: {srcFactor: 'src-alpha', dstFactor: 'one-minus-src-alpha'},
      alpha: {srcFactor: 'one', dstFactor: 'one-minus-src-alpha'},
    }}]},
    primitive: {topology: 'triangle-list'},
    multisample: {count: samples},
    depthStencil: {format: 'depth32float', depthWriteEnabled, depthCompare: 'greater'},
  });
  const shadowLayout = device.createPipelineLayout({bindGroupLayouts: [shadowFrameLayout, textureLayout]});
  const shadowPipeline = device.createRenderPipelineAsync({layout: shadowLayout,
    vertex: {module, entryPoint: 'shadow_vertex', buffers: [{arrayStride: 44, attributes: [
      {shaderLocation: 0, offset: 0, format: 'float32x3'},
      {shaderLocation: 2, offset: 24, format: 'float32x2'},
    ]}]},
    fragment: {module, entryPoint: 'shadow_alpha', targets: []},
    depthStencil: {format: 'depth24plus', depthWriteEnabled: true, depthCompare: 'less'},
  });
  const environmentPipeline = ocean ? import('./modelica-environment.mjs').then(async ({createModelicaEnvironment}) =>
    createModelicaEnvironment(device, format, await oceanResponse.text() + earth, sampleCount, release)) : undefined;
  const lightBeam = ocean && device.createRenderPipelineAsync({label: 'Modelica lighthouse beam', layout,
    vertex: {module, entryPoint: 'beacon_vertex'},
    fragment: {module, entryPoint: 'beacon_fragment', targets: [{format, blend: {
      color: {srcFactor: 'one', dstFactor: 'one'}, alpha: {srcFactor: 'zero', dstFactor: 'one'},
    }}]},
    primitive: {topology: 'triangle-strip'}, multisample: {count: sampleCount},
    depthStencil: {format: 'depth32float', depthCompare: 'greater-equal', depthWriteEnabled: false},
  });
  const precipitation = ocean && device.createRenderPipelineAsync({label: 'Modelica storm rain', layout,
    vertex: {module, entryPoint: 'rain_vertex', buffers: [{arrayStride: 12,
      attributes: [{shaderLocation: 0, offset: 0, format: 'float32x3'}]}]},
    fragment: {module, entryPoint: 'rain_fragment', targets: [{format, blend: {
      color: {srcFactor: 'src-alpha', dstFactor: 'one-minus-src-alpha'}, alpha: {srcFactor: 'one', dstFactor: 'one-minus-src-alpha'},
    }}]},
    primitive: {topology: 'line-list'}, multisample: {count: sampleCount},
    depthStencil: {format: 'depth32float', depthCompare: 'greater-equal', depthWriteEnabled: false},
  });
  const earthPass = createEarthPass(device,format,sampleCount,signal);
  const surfacePipeline = makePipeline(true), blendedPipeline = makePipeline(false);
  const capture = ocean && (sampleCount === 1 ? surfacePipeline : makePipeline(true, 1));
  const captureBlended = ocean && (sampleCount === 1 ? blendedPipeline : makePipeline(false, 1));
  const [pipeline, transparentPipeline, shadowDepthPipeline, environment, capturePipeline, captureTransparentPipeline,
    beamPipeline, rainPipeline, spray, effects] =
    await Promise.all([surfacePipeline, blendedPipeline, shadowPipeline, environmentPipeline,
      capture, captureBlended, lightBeam, precipitation, ocean && modelicaSpray(device, format, sampleCount, earth, release, signal),
      flightDraws(device, format, sampleCount, signal)]);
  const projection = new Matrix4(), transforms = rasterTransforms(signal), frame = new Float32Array(184);
  const frustum = new Frustum();
  const position = new Vector3();
  frame.set(up, 16);
  frame[19] = Number(ocean);
  const background = {r: .62, g: .76, b: .9};
  const frameBuffer = upload(device, frame, GPUBufferUsage.UNIFORM);
  const reflectedFrame = ocean ? new Float32Array(frame.length) : undefined;
  const reflectedBuffer = ocean ? upload(device, reflectedFrame, GPUBufferUsage.UNIFORM) : undefined;
  const transmittedFrame = ocean ? new Float32Array(frame.length) : undefined;
  const transmittedBuffer = ocean ? upload(device, transmittedFrame, GPUBufferUsage.UNIFORM) : undefined;
  const meshBuffers = modelicaMeshBuffers(device), materialBindings = new WeakMap();
  const draws = [], transparent = [], casters = [], reflected = [], reflectedTransparent = [], packedDraws = [];
  const shadows = modelicaShadows(device);
  const reflections = ocean ? modelicaReflections(device, format, rasterProjection) : undefined;
  const transmission = ocean ? modelicaWaterTarget(device, format, 'Modelica water refraction') : undefined;
  const instanceTint = new Color(), instanceMatrix = new Matrix4(), instanceWorld = new Matrix4();
  let instanceCount = 0;
  const instanceRows = new WeakMap();
  const whiteTint = new Color();
  let data, objectBuffer, frameBindings, shadowFrameBindings, reflectedBindings, transmittedBindings;
  const colorTexture = modelicaColorTextures(device, module);
  const reliefTexture = modelicaColorTextures(device, module, 'rgba8unorm');
  const textureSampler = modelicaTextureSamplers(device);
  const atmosphere = await earthPass;
  let depth, depthView, multisampled, multisampledView, target, diagnostics, ratio = Math.min(devicePixelRatio, 1.5);

  function resizePixels(width, height) {
    if (depth && width === canvas.width && height === canvas.height) return;
    canvas.width = Math.max(1, width);
    canvas.height = Math.max(1, height);
    depth?.destroy();
    depth = device.createTexture({size: [canvas.width, canvas.height], format: 'depth32float', sampleCount, usage: GPUTextureUsage.RENDER_ATTACHMENT|GPUTextureUsage.TEXTURE_BINDING});
    depthView = depth.createView();
    if (sampleCount > 1) {
      multisampled?.destroy();
      multisampled = device.createTexture({size: [canvas.width, canvas.height], sampleCount, format,
        usage: GPUTextureUsage.RENDER_ATTACHMENT});
      multisampledView = multisampled.createView();
    }
  }

  function setSize(width, height) {
    resizePixels(Math.round(width * ratio), Math.round(height * ratio));
  }

  function textureBindings(material) {
    const {terrainTextures, surfaceAppearance} = material.userData;
    const {print} = surfaceAppearance ?? {};
    const sand = terrainTextures?.ready.value;
    const map = sand ? terrainTextures.sand : material.map;
    const color = colorTexture(map);
    const sampler = textureSampler(...modelicaTextureAddress(map));
    const relief = reliefTexture(sand ? terrainTextures.height : material.bumpMap);
    const ink = colorTexture(print?.map);
    const normal = reliefTexture(material.normalMap);
    let cached = materialBindings.get(material);
    if (cached?.color === color && cached.relief === relief && cached.ink === ink &&
        cached.normal === normal && cached.sampler === sampler) return cached.bind;
    const bind = device.createBindGroup({layout: textureLayout, entries: [
      {binding: 0, resource: color},
      {binding: 1, resource: sampler},
      {binding: 2, resource: relief},
      {binding: 3, resource: ink},
      {binding: 4, resource: normal},
    ]});
    materialBindings.set(material, {color, relief, ink, normal, sampler, bind});
    return bind;
  }

  function reserveObjects(count) {
    if (data?.length >= count * objectFloats) return;
    const capacity = Math.max(64, 2 ** Math.ceil(Math.log2(count)));
    data = new Float32Array(capacity * objectFloats);
    objectBuffer?.destroy();
    objectBuffer = device.createBuffer({size: data.byteLength, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST});
    shadowFrameBindings = undefined;
    frameBindings = undefined;
  }

  function bindFrame() {
    const buffers = frameUniform => [
      {binding: 0, resource: {buffer: frameUniform}}, {binding: 1, resource: {buffer: objectBuffer}},
    ];
    shadowFrameBindings ??= device.createBindGroup({layout: shadowFrameLayout, entries: buffers(frameBuffer)});
    if (!frameBindings) {
      const entries = shadows.entries();
      frameBindings = device.createBindGroup({layout: frameLayout, entries: [...buffers(frameBuffer), ...entries]});
      if (reflectedBuffer) {
        reflectedBindings = device.createBindGroup({layout: frameLayout, entries: [...buffers(reflectedBuffer), ...entries]});
        transmittedBindings = device.createBindGroup({layout: frameLayout, entries: [...buffers(transmittedBuffer), ...entries]});
      }
    }
  }

  const meshGeometry = presentedGeometry();
  function collectMesh(object) {
    const {material} = object;
    if (!object.isMesh || !object.geometry?.getAttribute('position')?.count) return;
    const visible = !object.frustumCulled || frustum.intersectsObject(object);
    const casts = shadows.intersects(object);
    const reflects = reflections?.intersects(object);
    if (!visible && !casts && !reflects) return;
    const geometry = meshGeometry(object);
    const buffers = meshBuffers(geometry);
    const addDraw = (material, start, count) => {
      if (!material?.visible || material.isShaderMaterial || count < 3) return;
      const bind = textureBindings(material);
      const instances = object.isInstancedMesh ? object.count : 1;
      if (!instances) return;
      const draw = {buffers, object, material, start, count, instances, first: instanceCount, bind};
      const castsMaterial = casts && !material.transparent && material.depthWrite;
      if (castsMaterial) casters.push(draw);
      if (material.transparent && (visible || reflects)) {
        if (!geometry.boundingSphere) geometry.computeBoundingSphere();
        position.copy(geometry.boundingSphere.center).applyMatrix4(object.matrixWorld);
        if (reflects) {
          draw.mirrorDepth = reflections.depth(position);
          reflectedTransparent.push(draw);
        }
        if (visible) {
          draw.depth = position.applyMatrix4(view).z;
          transparent.push(draw);
        }
      } else {
        if (visible) draws.push(draw);
        if (reflects) reflected.push(draw);
      }
      if (castsMaterial || visible || reflects) {
        packedDraws.push(draw);
        instanceCount += instances;
      }
    };
    if (Array.isArray(material)) {
      for (const group of geometry.groups) addDraw(material[group.materialIndex], group.start, group.count);
    } else {
      const {start, count} = geometry.drawRange;
      addDraw(material, start, Math.min(count, buffers.count - start));
    }
  }

  function packDraw({object, material, instances, first}) {
    const at = first * objectFloats;
    if (!object.isInstancedMesh) {
      writeObject(object.matrixWorld, material, data, at, transforms.write, whiteTint, object.receiveShadow);
      return;
    }
    let materials = instanceRows.get(object);
    if (!materials) {
      materials = new WeakMap();
      instanceRows.set(object, materials);
    }
    const values = materialValues(material);
    let cached = materials.get(material);
    if (!cached || cached.rows.length !== instances * objectFloats ||
        cached.matrices !== object.instanceMatrix || cached.matrixVersion !== object.instanceMatrix.version ||
        cached.colors !== object.instanceColor || cached.colorVersion !== object.instanceColor?.version ||
        cached.receiveShadow !== object.receiveShadow || !cached.world.equals(object.matrixWorld) || values.some((value, i) => value !== cached.values[i])) {
      const rows = cached?.rows.length === instances * objectFloats ? cached.rows : new Float32Array(instances * objectFloats);
      const batch = transforms.instances?.(object, instances);
      for (let i = 0; i < instances; i++) {
        if (!batch) {
          object.getMatrixAt(i, instanceMatrix);
          instanceWorld.multiplyMatrices(object.matrixWorld, instanceMatrix);
        }
        if (object.instanceColor) object.getColorAt(i, instanceTint);
        writeObject(instanceWorld, material, rows, i * objectFloats, batch ?? transforms.write,
          object.instanceColor ? instanceTint : whiteTint, object.receiveShadow);
      }
      cached = {rows, matrices: object.instanceMatrix, matrixVersion: object.instanceMatrix.version,
        colors: object.instanceColor, colorVersion: object.instanceColor?.version,
        world: object.matrixWorld.clone(), receiveShadow: object.receiveShadow, values};
      materials.set(material, cached);
    }
    data.set(cached.rows, at);
  }

  function submitDraw(pass, {buffers, start, count, bind, instances, first}) {
    pass.setVertexBuffer(0, buffers.vertex);
    pass.setBindGroup(1, bind);
    if (buffers.index) {
      pass.setIndexBuffer(buffers.index, 'uint32');
      pass.drawIndexed(count, instances, start, 0, first);
    } else {
      pass.draw(count, instances, start, first);
    }
  }

  function submitTransparent(pass, layers, depth, withDepth, withoutDepth) {
    layers.sort((a, b) => a.object.renderOrder - b.object.renderOrder || a[depth] - b[depth]);
    let depthWrite = true;
    for (const draw of layers) {
      if (depthWrite !== draw.material.depthWrite) {
        depthWrite = draw.material.depthWrite;
        pass.setPipeline(depthWrite ? withDepth : withoutDepth);
      }
      submitDraw(pass, draw);
    }
  }

  const view = new Matrix4(), sources = lightSources();
  let rainGeometry, rainBuffer;
  const sprayMeshes = [];
  function render(scene, camera, world = {}) {
    const {yUp, tide, sun, waves, bed, eyeHeight = 0, waveTime = 0, lights = [], sunLight, clouds, beacon, rain, breakers, shafts, water, moonlight = 1, reflectionScale = 0, refractionScale = 0} = world;
    if (!depth) setSize(canvas.clientWidth, canvas.clientHeight);
    camera.updateMatrixWorld();
    view.copy(camera.matrixWorldInverse);
    projection.multiplyMatrices(camera.projectionMatrix, view);
    frustum.setFromProjectionMatrix(projection);
    writeRasterCamera(rasterProjection, frame, projection, camera);
    const reflection = reflections?.prepare(camera, tide, reflectionScale, world.surface && canvas);
    if (release) release.update(world);
    // Refraction reads depth per texel. At a placed vessel's waterline the
    // capture must resolve the same hull silhouette as the primary viewport.
    const refraction = transmission && world.surface && refractionScale > 0
      ? transmission.resize(canvas.width, canvas.height)
      : transmission?.resize(Math.max(1, Math.round(512 * refractionScale)), Math.max(1, Math.round(320 * refractionScale)));
    environment?.update(projection, camera, {tide, sun, waves, bed, eyeHeight, waveTime, clouds,
      reflection, refraction, refractionEnabled: refractionScale > 0, breakers, shafts, water, moonlight});
    scene.background?.getRGB?.(background, SRGBColorSpace);
    const beams = scene.userData.beams;
    const castsShadow = rasterLighting(frame, [sun?.x ?? 0, sun?.y ?? 0, sun?.z ?? 0, Boolean(yUp), Boolean(sun),
      Boolean(sunLight || world.earth), Boolean(clouds?.storm), eyeHeight, shafts ?? 0,
      tide ?? 0, waveTime, moonlight], beams?.data ?? [], beams?.count ?? 0);
    if (shadows.prepare(sunLight, frame, castsShadow)) frameBindings = undefined;
    packedDraws.length = 0;
    casters.length = 0;
    reflected.length = 0;
    reflectedTransparent.length = 0;
    draws.length = 0;
    transparent.length = 0;
    instanceCount = 0;
    scene.updateWorldMatrix(true, true);
    sources.begin(lights, beacon);
    sprayMeshes.length = 0;
    scene.traverseVisible(object => {
      if (!camera.layers.test(object.layers)) return;
      if ((ocean || yUp) && (object.isPointLight || object.isSpotLight) && !lights.includes(object)) {
        sources.append(object);
      }
      if (spray && object.userData.waterSpray) sprayMeshes.push(object);
      else collectMesh(object);
    });
    rasterLamps(frame, sources.records());
    // The Earth pass already includes precipitation clipped to scene depth.
    const rainSeeds = !world.earth && rain?.geometry.attributes.position;
    if (rainSeeds && rainSeeds !== rainGeometry) {
      rainBuffer?.destroy();
      rainGeometry = rainSeeds;
      rainBuffer = upload(device, rainSeeds.array, GPUBufferUsage.VERTEX);
    }
    if (rainSeeds) {
      rain.material.uniforms.rainWind.value.toArray(frame, 124);
      frame[129] = rain.material.uniforms.precipitationSnow?.value ?? 0;
      frame[130] = rain.material.uniforms.precipitationGain?.value ?? 1;
      clouds.travel.toArray(frame, 126);
    }
    device.queue.writeBuffer(frameBuffer, 0, frame);
    reserveObjects(instanceCount);
    bindFrame();
    transforms.collect?.(packedDraws);
    for (const draw of packedDraws) packDraw(draw);
    if (instanceCount) device.queue.writeBuffer(objectBuffer, 0, data, 0, instanceCount * objectFloats);

    const commands = device.createCommandEncoder();
    environment?.prepare(commands);
    if (frame[45] > 0) {
      const pass = shadows.begin(commands);
      pass.setPipeline(shadowDepthPipeline);
      pass.setBindGroup(0, shadowFrameBindings);
      for (const draw of casters) submitDraw(pass, draw);
      pass.end();
    }
    if (reflection?.enabled) {
      reflections.write(frame, reflectedFrame);
      device.queue.writeBuffer(reflectedBuffer, 0, reflectedFrame);
      const pass = reflections.begin(commands);
      pass.setPipeline(capturePipeline);
      pass.setBindGroup(0, reflectedBindings);
      for (const draw of reflected) submitDraw(pass, draw);
      submitTransparent(pass, reflectedTransparent, 'mirrorDepth', capturePipeline, captureTransparentPipeline);
      pass.end();
    }
    if (transmission && refractionScale > 0) {
      transmittedFrame.set(frame);
      transmittedFrame[47] = world.surface || Math.abs(eyeHeight) < camera.near ? 0 : eyeHeight < 0 ? 1 : -1;
      device.queue.writeBuffer(transmittedBuffer, 0, transmittedFrame);
      const pass = transmission.begin(commands, true);
      pass.setPipeline(capturePipeline);
      pass.setBindGroup(0, transmittedBindings);
      for (const draw of draws) submitDraw(pass, draw);
      pass.end();
    }
    const rendered=output?.texture ?? context.getCurrentTexture(), heat=effects?.prepare(scene,camera);
    target = rendered.createView();
    const color=multisampledView??target;
    const finalPass={view:color,resolveTarget:multisampledView?target:undefined,storeOp:multisampledView&&!heat?'discard':'store'};
    const air=world.earth && (!ocean || !(eyeHeight<0));
    let pass = commands.beginRenderPass({
      colorAttachments: [{...(air?{view:color,storeOp:'store'}:finalPass),clearValue:{...background,a:1},loadOp:'clear'}],
      depthStencilAttachment: {view:depthView,depthClearValue:0,depthLoadOp:'clear',depthStoreOp:air||heat?'store':'discard'},
    });
    environment?.draw(pass);
    pass.setPipeline(pipeline);
    pass.setBindGroup(0, frameBindings);
    for (const draw of draws) submitDraw(pass, draw);
    if(air){
      pass.end();
      atmosphere(commands,scene,camera,world,color,depthView,canvas.width,canvas.height);
      pass=commands.beginRenderPass({colorAttachments:[{...finalPass,loadOp:'load'}],
        depthStencilAttachment:{view:depthView,depthLoadOp:'load',depthStoreOp:heat?'store':'discard'}});
      pass.setPipeline(pipeline);
      pass.setBindGroup(0,frameBindings);
    }
    submitTransparent(pass, transparent, 'depth', pipeline, transparentPipeline);
    if (frame[119] > 0) {
      pass.setPipeline(beamPipeline);
      pass.setBindGroup(0, frameBindings);
      pass.draw(4);
    }
    if (spray) spray.draw(pass, camera, sprayMeshes, canvas.height, world);
    if (rainSeeds && frame[27] === 0) {
      pass.setPipeline(rainPipeline);
      pass.setBindGroup(0, frameBindings);
      pass.setVertexBuffer(0, rainBuffer);
      pass.draw(rainSeeds.count);
    }
    effects?.draw(pass);
    pass.end();
    if(heat)effects.refract(commands,rendered,color,depthView);
    device.queue.submit([commands.finish()]);
  }
  addEventListener('pagehide', () => device.destroy(), {once: true, signal});
  function renderDiagnostics(scene, camera) {
    if (!target) return;
    diagnostics ??= modelicaDiagnostics(device, module, format);
    diagnostics(target, scene, camera);
  }

  const displays=output ? undefined : await displayPass(device,signal);
  return {displays, render, renderDiagnostics, setSize, resizePixels, lost: device.lost, setPixelRatio(value) { ratio = value; }};
}
