import {oceanWaveTextures, writeOceanWaveInputs} from './modelica-wave-field.mjs';
import {createOceanCloudMap, oceanVaporTexture, writeOceanCloudInputs} from './modelica-sky.mjs';

export async function rayWaterBindings(device, pipeline, release) {
  const data = new Float32Array(148);
  const buffer = device.createBuffer({size: data.byteLength, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST});
  const textures = oceanWaveTextures(device);
  const getVapor = oceanVaporTexture(device);
  const cloudMap = await createOceanCloudMap(device, buffer);
  let revision, vaporView, group;
  return (encoder, eye, frame) => {
    const {tide = 0, sun, waves, bed, eyeHeight = eye.z - tide, waveTime = 0, breakers, clouds, shafts = 0, moonlight} = frame;
    release.update(frame);
    const updated = textures.update(waves, bed);
    const vapor = getVapor(clouds?.volume);
    if (updated !== revision || vapor !== vaporView) {
      revision = updated;
      vaporView = vapor;
      group = device.createBindGroup({layout: pipeline.getBindGroupLayout(1),
        entries: [{binding: 0, resource: {buffer}}, {binding: 5, resource: vapor},
          {binding: 6, resource: cloudMap.view}, {binding: 7, resource: cloudMap.sampler}, {binding:15,resource:release.resource}, ...textures.entries()]});
    }
    if (frame.yUp) data.set([eye.x, -eye.z, eye.y], 32);
    else eye.toArray(data, 32);
    data[35] = tide;
    sun?.toArray(data, 36);
    writeOceanWaveInputs(data, {waves, bed, eyeHeight, waveTime, breakers, moonlight});
    writeOceanCloudInputs(data, clouds);
    data[125] = Number(frame.refractionScale > 0);
    data[126] = shafts;
    device.queue.writeBuffer(buffer, 0, data);
    cloudMap.draw(encoder, vaporView, data);
    return group;
  };
}
