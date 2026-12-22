import {Frustum, Matrix4} from './vendor/three.module.mjs';

export const shadowEntries = `
struct ShadowVertex {
    @builtin(position) position: vec4<f32>,
    @location(0) uv: vec2<f32>,
    @location(1) @interpolate(flat) index: u32,
};

@vertex fn shadow_vertex(
    @location(0) position: vec3<f32>, @location(2) uv: vec2<f32>,
    @builtin(instance_index) index: u32,
) -> ShadowVertex {
    var clip = frame.sun_projection * objects[index].world * vec4<f32>(position, 1.0);
    clip.z = 0.5 * (clip.z + clip.w);
    return ShadowVertex(clip, uv, index);
}

@fragment fn shadow_alpha(in: ShadowVertex) {
    let object = objects[in.index];
    if (textureSample(image, image_sampler, in.uv).a * object.tint.a < object.alpha_cutoff) { discard; }
}
`;

export function modelicaShadows(device) {
  const projection = new Matrix4(), frustum = new Frustum();
  const sampler = device.createSampler({compare: 'less-equal', minFilter: 'linear', magFilter: 'linear'});
  let size, depth, view, enabled = false;
  return {
    prepare(light, frame) {
      enabled = Boolean(light?.castShadow && frame[22] > .025);
      const resolution = enabled ? Math.min(light.shadow.mapSize.x, device.limits.maxTextureDimension2D) : 1;
      const changed = size !== resolution;
      if (changed) {
        size = resolution;
        depth?.destroy();
        depth = device.createTexture({label: 'Modelica sun shadow map', size: [size, size], format: 'depth24plus',
          usage: GPUTextureUsage.RENDER_ATTACHMENT | GPUTextureUsage.TEXTURE_BINDING});
        view = depth.createView();
      }
      frame[45] = enabled ? 1 / size : 0;
      if (enabled) {
        light.updateWorldMatrix(true, false);
        light.shadow.updateMatrices(light);
        const camera = light.shadow.camera;
        projection.multiplyMatrices(camera.projectionMatrix, camera.matrixWorldInverse).toArray(frame, 48);
        frustum.setFromProjectionMatrix(projection);
        frame[46] = light.shadow.normalBias;
      }
      return changed;
    },
    intersects(object) {
      return enabled && object.castShadow && (!object.frustumCulled || frustum.intersectsObject(object));
    },
    entries() {
      return [{binding: 2, resource: view}, {binding: 3, resource: sampler}];
    },
    begin(commands) {
      return commands.beginRenderPass({label: 'Modelica sun shadows', colorAttachments: [],
        depthStencilAttachment: {view, depthClearValue: 1, depthLoadOp: 'clear', depthStoreOp: 'store'}});
    },
  };
}
