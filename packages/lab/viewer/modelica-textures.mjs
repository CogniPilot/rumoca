import {ClampToEdgeWrapping, MirroredRepeatWrapping, RepeatWrapping} from './frames.mjs';

const addressModes = new Map([
  [ClampToEdgeWrapping, 'clamp-to-edge'],
  [RepeatWrapping, 'repeat'],
  [MirroredRepeatWrapping, 'mirror-repeat'],
]);

export function modelicaTextureSamplers(device) {
  const samplers = new Map();
  return (addressModeU, addressModeV) => {
    const key = addressModeU + '/' + addressModeV;
    if (!samplers.has(key)) {
      samplers.set(key, device.createSampler({magFilter: 'linear', minFilter: 'linear', mipmapFilter: 'linear',
        maxAnisotropy: 8, addressModeU, addressModeV}));
    }
    return samplers.get(key);
  };
}

export function modelicaTextureAddress(map) {
  return [addressModes.get(map?.wrapS) ?? 'repeat', addressModes.get(map?.wrapT) ?? 'repeat'];
}

// A Modelica pixel buffer is tightly packed RGBA8. Other numeric data
// textures (e.g. packed floats) do not represent display colours.
export function modelicaColorImage(map) {
  const image = map?.image;
  if (!image?.width || !image.height) return;
  const {data, width, height} = image;
  if (data === undefined) return image;
  if ((data instanceof Uint8Array || data instanceof Uint8ClampedArray) &&
      data.length === 4 * width * height) return image;
}

export function drawableImage(image) {
  if (!image?.data) return image;
  const {data, width, height} = image;
  const canvas = Object.assign(document.createElement('canvas'), {width, height});
  const bytes = new Uint8ClampedArray(data.buffer, data.byteOffset, data.byteLength);
  canvas.getContext('2d').putImageData(new ImageData(bytes, width, height), 0, 0);
  return canvas;
}

export function uploadColorImage(queue, target, image, flipY = false) {
  const {data, width, height} = image;
  if (image.display?.device.queue === queue && image.display.texture) {
    const encoder=image.display.device.createCommandEncoder();
    encoder.copyTextureToTexture({texture:image.display.texture},target,[width,height]);
    queue.submit([encoder.finish()]);
  } else if (data && !flipY) queue.writeTexture(target, data, {bytesPerRow: width * 4}, [width, height]);
  else queue.copyExternalImageToTexture({source: drawableImage(image), flipY}, target, [width, height]);
}

// Average adjacent texels once when uploading a color texture. The sRGB
// attachment encodes the linear average for the next level to sample.
export function modelicaColorTextures(device, module, format = 'rgba8unorm-srgb') {
  const linear = device.createSampler({minFilter: 'linear', magFilter: 'linear'});
  const pipeline = device.createRenderPipeline({layout: 'auto',
    vertex: {module, entryPoint: 'mip_vertex'}, fragment: {module, entryPoint: 'mip_fragment', targets: [{format}]}});
  const textures = new WeakMap();
  let white;

  function mipBindings({texture, levels}) {
    const layout = pipeline.getBindGroupLayout(0);
    const passes = [];
    let source = texture.createView({baseMipLevel: 0, mipLevelCount: 1});
    for (let level = 1; level < levels; level++) {
      const view = texture.createView({baseMipLevel: level, mipLevelCount: 1});
      const bindings = device.createBindGroup({layout, entries: [
        {binding: 5, resource: source}, {binding: 6, resource: linear},
      ]});
      passes.push({bindings, target: {colorAttachments: [{view, loadOp: 'clear', storeOp: 'store'}]}});
      source = view;
    }
    return passes;
  }

  function generateLevels(entry) {
    // Keep mip views and bind groups across updates to live instrument maps.
    const passes = entry.passes ?? mipBindings(entry);
    if (entry.image) entry.passes = passes;
    const commands = device.createCommandEncoder();
    for (const {bindings, target} of passes) {
      const pass = commands.beginRenderPass(target);
      pass.setPipeline(pipeline);
      pass.setBindGroup(0, bindings);
      pass.draw(3);
      pass.end();
    }
    device.queue.submit([commands.finish()]);
  }

  function allocate(width, height, levels) {
    const texture = device.createTexture({size: [width, height], format, mipLevelCount: levels,
      usage: GPUTextureUsage.COPY_DST | GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.RENDER_ATTACHMENT});
    return {texture, view: texture.createView(), width, height, levels};
  }

  return map => {
    const image = modelicaColorImage(map);
    if (!image) {
      if (!white) {
        white = allocate(1, 1, 1);
        device.queue.writeTexture({texture: white.texture}, new Uint8Array([255, 255, 255, 255]), {bytesPerRow: 4}, [1, 1]);
      }
      return white.view;
    }

    // The compositor already rendered this material on this device, including
    // its mip chain. Reuse the sampled view for every mesh that shares it.
    if (image.display?.device === device && image.display.sampled && format === 'rgba8unorm-srgb') {
      return image.display.sampled;
    }
    const {width, height} = image;
    const levels = map.generateMipmaps === false ? 1 : 1 + Math.floor(Math.log2(Math.max(width, height)));
    let entry = textures.get(map);
    if (!entry || entry.width !== width || entry.height !== height || entry.levels !== levels) {
      entry?.texture.destroy();
      entry = allocate(width, height, levels);
      textures.set(map, entry);
    }
    if (entry.image !== image || entry.version !== map.version) {
      uploadColorImage(device.queue, {texture: entry.texture}, image, map.flipY);
      if (levels > 1) generateLevels(entry);
      entry.image = image;
      entry.version = map.version;
    }
    return entry.view;
  };
}

// Device-side composition for display lists produced by the shared GUI evaluator.
// All render targets remain on the owning viewport's queue.
export async function displayPass(device,signal,layerTarget) {
  const source=await fetch(new URL('./assets/modelica-render/DisplayBindings.wgsl',import.meta.url),{signal});
  if(!source.ok)throw Error('Missing Modelica display shader');
  const module=device.createShaderModule({label:'Lab display',code:await source.text()});
  const format='rgba8unorm', srgb='rgba8unorm-srgb', usage=GPUTextureUsage.RENDER_ATTACHMENT|GPUTextureUsage.TEXTURE_BINDING;
  const sheets=new WeakMap(), tiles=new WeakMap();
  const sampler=device.createSampler({minFilter:'linear',magFilter:'linear'});
  function pipeline(vertex,fragment,stride=0,attributes=[]) {
    const blend=vertex==='sheet'&&fragment!=='lens'?undefined:{
      color:{srcFactor:'src-alpha',dstFactor:'one-minus-src-alpha'},
      alpha:{srcFactor:'one',dstFactor:'one-minus-src-alpha'}};
    const buffers=stride?[{arrayStride:stride,stepMode:'instance',attributes:
      attributes.map(([format,offset],shaderLocation)=>({shaderLocation,format,offset}))}]:[];
    return device.createRenderPipelineAsync({layout:'auto',primitive:{topology:'triangle-strip'},
      vertex:{module,entryPoint:vertex,buffers},fragment:{module,entryPoint:fragment,targets:[{format:fragment==='filter_mip'?srgb:format,blend}]}});
  }
  const [ink,chart,lens,resolve,mipmap,scale]=await Promise.all([
    pipeline('mark','coverage',40,[['float32x4',0],['float32x4',16],['float32',32],['unorm8x4',36]]),
    pipeline('tile','survey',16,[['float32x4',0]]),pipeline('sheet','lens'),pipeline('sheet','resolve'),
    pipeline('sheet','filter_mip'),layerTarget && pipeline('sheet','resample')]);
  function bind(pipeline,resources) {
    return device.createBindGroup({layout:pipeline.getBindGroupLayout(0),entries:
      resources.flatMap((resource,binding)=>resource?[{resource,binding}]:[])});
  }
  function targets(map,size,base) {
    const layer=layerTarget?.(map);
    if(layer){
      const pipeline=layer.resize?scale:resolve;
      return {sampled:layer.sampled,passes:[{pipeline,view:layer.view,group:bind(pipeline,[null,base,layer.resize&&sampler])}]};
    }
    const levels=map.generateMipmaps===false?1:Math.min(3,1+Math.floor(Math.log2(Math.max(...size))));
    const texture=device.createTexture({size,format,viewFormats:[srgb],mipLevelCount:levels,
      usage:usage|GPUTextureUsage.COPY_SRC});
    const passes=[];
    for(let i=0;i<levels;i++){
      const pipeline=i?mipmap:resolve;
      const view=texture.createView({format:i?srgb:format,baseMipLevel:i,mipLevelCount:1});
      passes.push({pipeline,view,group:bind(pipeline,[null,base])});
      // The first pass writes encoded colours. Filter later levels in linear light.
      base=i?view:texture.createView({format:srgb,baseMipLevel:0,mipLevelCount:1});
    }
    return {passes,texture,sampled:texture.createView({format:srgb})};
  }
  function page(map,external) {
    let data=sheets.get(map);
    if(data)return data;
    const {width,height}=map.image,size=[width,height];
    const work=device.createTexture({size,format,usage:usage|GPUTextureUsage.COPY_SRC});
    const uniform=device.createBuffer({size:48,usage:GPUBufferUsage.COPY_DST|GPUBufferUsage.UNIFORM});
    const base=work.createView();
    data={device,uniform,work,base,groups:new WeakMap(),marks:bind(ink,[{buffer:uniform}])};
    if(!external)Object.assign(data,targets(map,size,base));
    map.addEventListener('dispose',()=>{
      for(const resource of [work,data.texture,uniform,data.vertices,data.labels,data.rects])resource?.destroy();
    },{once:true});
    sheets.set(map,data);
    return data;
  }
  function survey({image,revision}) {
    // Static survey images never change. A live chart reuses its canvas.
    let tile=tiles.get(image);
    if(tile && tile.revision===revision)return tile.texture;
    const size=[image.width,image.height];
    if(!tile){
      tile={texture:device.createTexture({size,format,usage:usage|GPUTextureUsage.COPY_DST})};
      tiles.set(image,tile);
    }
    device.queue.copyExternalImageToTexture({source:image},{texture:tile.texture},size);
    tile.revision=revision;
    return tile.texture;
  }
  function blit(pass,sheet,pipeline,tile,index=0) {
    if(!sheet.groups.has(tile))sheet.groups.set(tile,bind(pipeline,[{buffer:sheet.uniform},tile.createView(),sampler]));
    pass.setPipeline(pipeline);
    pass.setBindGroup(0,sheet.groups.get(tile));
    pass.draw(4,1,0,index);
  }
  function upload(buffer,bytes) {
    if(!buffer||buffer.size<bytes.byteLength){
      buffer?.destroy();
      buffer=device.createBuffer({size:2**Math.ceil(Math.log2(bytes.byteLength)),
        usage:GPUBufferUsage.COPY_DST|GPUBufferUsage.VERTEX});
    }
    device.queue.writeBuffer(buffer,0,bytes);
    return buffer;
  }
  let encoder;
  function flush() {
    if(!encoder)return;
    const batch=encoder;
    encoder=undefined;
    device.queue.submit([batch.finish()]);
  }
  function paint(map,bytes,background={},canvasContext) {
    const {turn=[1,0],shade=[0,0,0,0],images,clearValue=[0,0,0,0],video,gain=1,contrast=1}=background;
    const sheet=page(map,canvasContext);
    const {width,height}=map.image;
    device.queue.writeBuffer(sheet.uniform,0,new Float32Array([width,height,...turn,gain,contrast,0,0,...shade]));
    encoder??=device.createCommandEncoder({label:"Modelica displays"});
    const pass=encoder.beginRenderPass({colorAttachments:[{view:sheet.base,loadOp:'clear',storeOp:'store',clearValue}]});
    if(video)blit(pass,sheet,lens,video);
    if(images?.length){
      sheet.rects=upload(sheet.rects,new Float32Array(images.flatMap(item=>item.rect)));
      pass.setVertexBuffer(0,sheet.rects);
      images.forEach((tile,i)=>blit(pass,sheet,chart,survey(tile),i));
    }
    if(background.labels?.length){
      sheet.labels=upload(sheet.labels,background.labels);
      pass.setPipeline(ink);
      pass.setBindGroup(0,sheet.marks);
      pass.setVertexBuffer(0,sheet.labels);
      pass.draw(4,background.labels.length/40);
    }
    if(bytes.length){
      sheet.vertices=upload(sheet.vertices,bytes);
      pass.setPipeline(ink);
      pass.setBindGroup(0,sheet.marks);
      pass.setVertexBuffer(0,sheet.vertices);
      pass.draw(4,bytes.length/40);
    }
    pass.end();
    if(canvasContext){
      encoder.copyTextureToTexture({texture:sheet.work},{texture:canvasContext.getCurrentTexture()},[width,height]);
      delete map.image.display;
      return;
    }
    if(!sheet.passes)Object.assign(sheet,targets(map,[width,height],sheet.base));
    for(const {view,pipeline,group} of sheet.passes){
      const output=encoder.beginRenderPass({colorAttachments:[{view,loadOp:'clear',storeOp:'store'}]});
      output.setPipeline(pipeline);
      output.setBindGroup(0,group);
      output.draw(4);
      output.end();
    }
    map.image.display=sheet;
  }
  // The browser composites transparent GUI layers directly from the render
  // attachment. These surfaces do not need a material resolve or mip chain.
  let overlayBuffers;
  function overlay(context,bytes){
    if(!overlayBuffers){
      const uniform=device.createBuffer({size:48,usage:GPUBufferUsage.COPY_DST|GPUBufferUsage.UNIFORM});
      overlayBuffers={uniform,group:bind(ink,[{buffer:uniform}])};
      signal.addEventListener('abort',()=>{
        uniform.destroy();
        overlayBuffers.vertices?.destroy();
      },{once:true});
    }
    const sheet=overlayBuffers;
    const texture=context.getCurrentTexture();
    device.queue.writeBuffer(sheet.uniform,0,new Float32Array([texture.width,texture.height]));
    sheet.vertices=upload(sheet.vertices,bytes);
    encoder??=device.createCommandEncoder({label:"Modelica overlay"});
    const pass=encoder.beginRenderPass({colorAttachments:[{view:texture.createView(),loadOp:'clear',storeOp:'store'}]});
    pass.setPipeline(ink);
    pass.setBindGroup(0,sheet.group);
    pass.setVertexBuffer(0,sheet.vertices);
    pass.draw(4,bytes.length/40);
    pass.end();
    flush();
  }
  return {device,paint,flush,overlay};
}
