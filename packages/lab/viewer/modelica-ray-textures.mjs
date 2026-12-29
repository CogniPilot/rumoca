import {ClampToEdgeWrapping} from './frames.mjs';
import {drawableImage, modelicaColorImage, modelicaTextureSamplers, uploadColorImage} from './modelica-textures.mjs';

const layerStride = 256;
const clampLayerOffset = 5 * layerStride;

function textureBank(device, width, height, layers, mipmapped) {
  const limit = Math.min(layers, device.limits.maxTextureArrayLayers);
  const mipLevelCount = mipmapped ? 1 + Math.floor(Math.log2(Math.max(width, height))) : 1;
  const texture = device.createTexture({
    size: [width, height, limit], mipLevelCount, format: 'rgba8unorm-srgb', viewFormats:['rgba8unorm'],
    usage: GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.COPY_DST | GPUTextureUsage.RENDER_ATTACHMENT,
  });
  const canvas = document.createElement('canvas');
  const painter = canvas.getContext('2d', {willReadFrequently:true});
  return {
    view: texture.createView({dimension: '2d-array'}),
    limit,
    count: 0,
    target(index,image) {
      const layer={dimension:'2d',baseArrayLayer:index,arrayLayerCount:1,mipLevelCount:1};
      return {view:texture.createView({...layer,format:'rgba8unorm'}),sampled:texture.createView(layer),
        resize:width!==image.width || height!==image.height};
    },
    upload(index, image, flipY) {
      if (mipLevelCount === 1 && image?.width === width && image.height === height) {
        uploadColorImage(device.queue, {texture, origin: {z: index}}, image, flipY);
        return;
      }
      image = drawableImage(image);
      for (let mipLevel = 0; mipLevel < mipLevelCount; mipLevel++) {
        const w = Math.max(1, width >> mipLevel), h = Math.max(1, height >> mipLevel);
        if (canvas.width === w && canvas.height === h) painter.clearRect(0, 0, w, h);
        else {
          canvas.width = w;
          canvas.height = h;
        }
        painter.imageSmoothingQuality = 'high';
        if (image) {
          if (flipY) painter.setTransform(1,0,0,-1,0,h);
          painter.drawImage(image, 0, 0, w, h);
          if (flipY) painter.resetTransform();
        }
        else {
          painter.fillStyle = '#fff';
          painter.fillRect(0, 0, w, h);
        }
        // Some accelerated canvas backends discard a resized backing store
        // before the queued copy runs. Snapshot each static mip before reuse.
        const {data} = painter.getImageData(0,0,w,h);
        device.queue.writeTexture({texture, mipLevel, origin:{z:index}},
          data, {bytesPerRow:w*4}, [w,h]);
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
    // Live instruments have small glyphs and update often. Avoid CPU mipmap
    // generation and preserve the native 4:3 combiner resolution.
    textureBank(device, 960, 720, 2, false),
    textureBank(device, 512, 512, 8, false),
  ];
  const sampler = modelicaTextureSamplers(device);
  banks[0].upload(banks[0].count++, null, false);
  const entries = new WeakMap();
  function reserve(map,image) {
    const previous=entries.get(map);
    if(previous)return previous;
    const wide = image.width >= 2048 && image.width >= image.height * 4;
    const tall = image.height >= 768 && image.height >= image.width * 1.5;
    const preferred = map.userData?.instrument ? (image.width > 640 ? 3 : 4) : wide ? 1 : tall ? 2 : 0;
    const bankIndex = banks[preferred].count < banks[preferred].limit ? preferred : 0;
    const bank = banks[bankIndex];
    if (bank.count >= bank.limit) return;
    const index = bank.count++;
    const entry={bank,index,layer:bankIndex * layerStride + index};
    entries.set(map,entry);
    return entry;
  }
  // Resolve into the same layer the rays will sample, including non-square
  // displays. No canvas snapshot or intermediate RGBA upload is required.
  function displayTarget(map) {
    const entry=reserve(map,map.image);
    if(!entry)throw Error('No free display texture layers');
    return entry.target??=entry.bank.target(entry.index,map.image);
  }
  function layer(map) {
    const image = modelicaColorImage(map);
    if (!image) return 0;
    const entry = reserve(map,image);
    if(!entry)return 0;
    if (entry.image !== image || entry.version !== map.version) {
      if(!entry.target || image.display?.device!==device)entry.bank.upload(entry.index,image,map.flipY);
      entry.image=image;
      entry.version=map.version;
    }
    const clamp = map.wrapS === ClampToEdgeWrapping && map.wrapT === ClampToEdgeWrapping ? clampLayerOffset : 0;
    return entry.layer + clamp;
  }
  return {layer, displayTarget, bindings: [
    {binding: 4, resource: banks[0].view}, {binding: 5, resource: sampler('repeat', 'repeat')},
    {binding: 7, resource: banks[1].view}, {binding: 8, resource: banks[2].view},
    {binding: 11, resource: banks[3].view}, {binding: 12, resource: banks[4].view},
    {binding: 10, resource: sampler('clamp-to-edge', 'clamp-to-edge')},
  ]};
}

export {clampLayerOffset, layerStride};
