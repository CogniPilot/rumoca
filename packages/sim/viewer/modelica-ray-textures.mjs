import {ClampToEdgeWrapping} from './vendor/three.module.mjs';
import {modelicaTextureSamplers} from './modelica-textures.mjs';

const layerStride = 256;
const clampLayerOffset = 3 * layerStride;

function textureBank(device, width, height, layers, mipmapped) {
  const limit = Math.min(layers, device.limits.maxTextureArrayLayers);
  const mipLevelCount = mipmapped ? 1 + Math.floor(Math.log2(Math.max(width, height))) : 1;
  const texture = device.createTexture({
    size: [width, height, limit], mipLevelCount, format: 'rgba8unorm-srgb',
    usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST | GPUTextureUsage.RENDER_ATTACHMENT,
  });
  const canvas = document.createElement('canvas');
  const painter = canvas.getContext('2d');
  return {
    view: texture.createView({dimension: '2d-array'}),
    limit,
    count: 0,
    upload(index, image, flipY) {
      for (let mipLevel = 0; mipLevel < mipLevelCount; mipLevel++) {
        const w = Math.max(1, width >> mipLevel), h = Math.max(1, height >> mipLevel);
        if (canvas.width === w && canvas.height === h) painter.clearRect(0, 0, w, h);
        else {
          canvas.width = w;
          canvas.height = h;
        }
        painter.imageSmoothingQuality = 'high';
        if (image) painter.drawImage(image, 0, 0, w, h);
        else {
          painter.fillStyle = '#fff';
          painter.fillRect(0, 0, w, h);
        }
        device.queue.copyExternalImageToTexture({source: canvas, flipY},
          {texture, mipLevel, origin: {z: index}}, [w, h]);
      }
    },
  };
}

export function rayTextures(device) {
  // Keep most scenery textures compact, with native aspect ratios for artwork
  // that loses small features when compressed into the square array.
  const banks = [
    textureBank(device, 192, 192, 144, false),
    textureBank(device, 4096, 512, 4, true),
    textureBank(device, 512, 1024, 8, true),
  ];
  const sampler = modelicaTextureSamplers(device);
  banks[0].upload(banks[0].count++, null, false);
  const entries = new WeakMap();
  function layer(map) {
    const image = map?.image;
    if (!image?.width || !image.height || image.data) return 0;
    const previous = entries.get(map);
    const clamp = map.wrapS === ClampToEdgeWrapping && map.wrapT === ClampToEdgeWrapping ? clampLayerOffset : 0;
    if (previous?.image === image && previous.version === map.version) return previous.layer + clamp;
    const wide = image.width >= 2048 && image.width >= image.height * 4;
    const tall = image.height >= 768 && image.height >= image.width * 1.5;
    const preferred = wide ? 1 : tall ? 2 : 0;
    const bankIndex = previous?.bankIndex ?? (banks[preferred].count < banks[preferred].limit ? preferred : 0);
    const bank = banks[bankIndex];
    if (!previous && bank.count >= bank.limit) return 0;
    const index = previous?.index ?? bank.count++;
    const encoded = bankIndex * layerStride + index;
    bank.upload(index, image, map.flipY);
    entries.set(map, {image, version: map.version, bankIndex, index, layer: encoded});
    return encoded + clamp;
  }
  return {layer, bindings: [
    {binding: 4, resource: banks[0].view}, {binding: 5, resource: sampler('repeat', 'repeat')},
    {binding: 7, resource: banks[1].view}, {binding: 8, resource: banks[2].view},
    {binding: 10, resource: sampler('clamp-to-edge', 'clamp-to-edge')},
  ]};
}

export {clampLayerOffset, layerStride};
