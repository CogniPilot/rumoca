import {Frustum, Matrix4} from './frames.mjs';

export function modelicaShadows(device) {
  const projection = new Matrix4(), frustum = new Frustum();
  const sampler = device.createSampler({compare: 'less-equal', minFilter: 'linear', magFilter: 'linear'});
  let size, depth, view, enabled = false;
  return {
    prepare(light, frame, castsShadow) {
      enabled = Boolean(light?.castShadow && castsShadow);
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
