import {cloudPass, cloudShift, precipitationShelter} from './generated/scene-projections.mjs';
import {sceneToEnu} from './frames.mjs';

export const shelterFloats=16*8;

export function writeShelters(target,camera,weather,shelters) {
  if(!shelters?.length || !(weather.rain || weather.snow || weather.hail))return 0;
  const [e,n,h]=sceneToEnu(camera.position), sample={};
  let count=0;
  for(const volume of shelters){
    precipitationShelter(sample,e,n,h,...volume);
    if(!sample.nearby)continue;
    if(count<16)target.set(volume,8*count++);
    else if(sample.inside)target.set(volume,shelterFloats-8);
  }
  return count;
}

export function oceanVaporTexture(device) {
  let source, texture, view;
  return volume => {
    if (view && source === volume) return view;
    const {width = 1, height = 1, depth = 1, data} = volume?.image ?? {};
    const size = [width, height, depth];
    texture?.destroy();
    texture = device.createTexture({dimension: '3d', size, format: 'r8unorm',
      usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST});
    device.queue.writeTexture({texture}, data ?? new Uint8Array([0]),
      {bytesPerRow: width, rowsPerImage: height}, size);
    source = volume;
    view = texture.createView();
    return view;
  };
}

export function writeOceanCloudInputs(data, clouds) {
  data[104] = cloudShift(clouds?.travel.x ?? 0);
  data[105] = cloudShift(clouds?.travel.y ?? 0);
  data[106] = Number(Boolean(clouds?.storm));
  data[107] = clouds?.detail ?? 0;
}

export async function createOceanCloudMap(device, cameraBuffer) {
  const format = 'rgba16float';
  const texture = device.createTexture({size: [512, 192], format,
    usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.RENDER_ATTACHMENT});
  const view = texture.createView();
  const module = device.createShaderModule({label: 'Ocean cloud transfer', code: cloudPass});
  const pipeline = await device.createRenderPipelineAsync({layout: 'auto',
    vertex: {module, entryPoint: 'vertex'}, fragment: {module, entryPoint: 'pixel', targets: [{format}]}});
  const vaporSampler = device.createSampler({magFilter: 'linear', minFilter: 'linear',
    addressModeU: 'repeat', addressModeV: 'repeat', addressModeW: 'repeat'});
  const sampler = device.createSampler({magFilter: 'linear', minFilter: 'linear', addressModeU: 'repeat'});
  let source, group, previous;
  return {
    view, sampler,
    draw(encoder, vapor, frame) {
      if (!frame[107]) return;
      const inputs = [frame[36], frame[37], frame[38], frame[104], frame[105], frame[106], frame[107], frame[144]];
      if (source === vapor && inputs.every((value, index) => value === previous[index])) return;
      if (source !== vapor) {
        source = vapor;
        group = device.createBindGroup({layout: pipeline.getBindGroupLayout(0), entries: [
          {binding: 0, resource: {buffer: cameraBuffer}}, {binding: 1, resource: vapor},
          {binding: 2, resource: vaporSampler},
        ]});
      }
      previous = inputs;
      const pass = encoder.beginRenderPass({colorAttachments: [{view, loadOp: 'clear', storeOp: 'store'}]});
      pass.setPipeline(pipeline);
      pass.setBindGroup(0, group);
      pass.draw(3);
      pass.end();
    },
  };
}
