import {createOceanCloudMap, oceanVaporTexture, writeOceanCloudInputs} from './modelica-sky.mjs';
import {oceanWaveTextures, writeOceanWaveInputs} from './modelica-wave-field.mjs';
import {Matrix4} from './frames.mjs';

export async function createModelicaEnvironment(device, format, source, sampleCount, release) {
  const module = device.createShaderModule({label: 'Modelica Ocean environment', code: source + release.source});
  const pipeline = await device.createRenderPipelineAsync({
    layout: 'auto',
    vertex: {module, entryPoint: 'fullscreen'},
    fragment: {module, entryPoint: 'environment', targets: [{format}]},
    multisample: {count: sampleCount},
    depthStencil: {format: 'depth32float', depthCompare: 'greater-equal', depthWriteEnabled: true},
  });
  const data = new Float32Array(148), inverse = new Matrix4();
  const cameraBuffer = device.createBuffer({size: data.byteLength, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST});
  const waveTextures = oceanWaveTextures(device);
  const getVapor = oceanVaporTexture(device);
  const cloudMap = await createOceanCloudMap(device, cameraBuffer);
  let waveRevision, vaporView, mirrorView, throughView, throughDepth, group;
  return {
    update(projection, camera, {tide, sun, waves, bed, eyeHeight, waveTime, clouds, reflection, refraction, refractionEnabled, breakers, shafts, water, moonlight}) {
      const revision = waveTextures.update(waves, bed, true);
      if (waveRevision !== revision) { waveRevision = revision; group = undefined; }
      const vapor = getVapor(clouds?.volume);
      if (vaporView !== vapor) { vaporView = vapor; group = undefined; }
      if (mirrorView !== reflection.view || throughView !== refraction.view) {
        mirrorView = reflection.view;
        throughView = refraction.view;
        throughDepth = refraction.depth;
        group = undefined;
      }
      group ??= device.createBindGroup({layout: pipeline.getBindGroupLayout(0), entries: [
        {binding: 0, resource: {buffer: cameraBuffer}},
        ...waveTextures.entries(),
        {binding: 5, resource: vaporView},
        {binding: 6, resource: mirrorView},
        {binding: 7, resource: throughView},
        {binding: 8, resource: throughDepth},
        {binding: 13, resource: cloudMap.view},
        {binding: 14, resource: cloudMap.sampler},
        {binding: 15, resource: release.resource},
      ]});
      projection.toArray(data, 0);
      inverse.copy(projection).invert().toArray(data, 16);
      data.set(camera.matrixWorld.elements.slice(12, 15), 32);
      data[35] = tide;
      sun.toArray(data, 36);
      writeOceanWaveInputs(data, {waves, bed, eyeHeight, waveTime, breakers, moonlight});
      writeOceanCloudInputs(data, clouds);
      reflection.projection.toArray(data, 108);
      data[124] = Number(reflection.enabled);
      data[125] = Number(refractionEnabled);
      data[126] = shafts ?? 0;
      data[127] = water?.wind ?? waves?.wind ?? 0;
      device.queue.writeBuffer(cameraBuffer, 0, data);
    },
    prepare(encoder) {
      cloudMap.draw(encoder, vaporView, data);
    },
    draw(pass) {
      pass.setPipeline(pipeline);
      pass.setBindGroup(0, group);
      pass.draw(3);
    },
  };
}
