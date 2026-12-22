// Average adjacent texels once when uploading a color texture. The sRGB
// attachment encodes the linear average for the next level to sample.
const mipmap = `
@group(0) @binding(0) var image: texture_2d<f32>;
@group(0) @binding(1) var linear_sampler: sampler;

struct Corner {
    @builtin(position) position: vec4<f32>,
    @location(0) uv: vec2<f32>,
};

@vertex fn vertex(@builtin(vertex_index) index: u32) -> Corner {
    let corner = array<vec2<f32>, 3>(vec2<f32>(-1.0, -1.0), vec2<f32>(3.0, -1.0), vec2<f32>(-1.0, 3.0))[index];
    return Corner(vec4<f32>(corner, 0.0, 1.0), vec2<f32>(0.5, 0.5) + corner * vec2<f32>(0.5, -0.5));
}

@fragment fn fragment(in: Corner) -> @location(0) vec4<f32> {
    return textureSample(image, linear_sampler, in.uv);
}
`;

export function modelicaColorTextures(device) {
  const format = 'rgba8unorm-srgb';
  const linear = device.createSampler({minFilter: 'linear', magFilter: 'linear'});
  const module = device.createShaderModule({code: mipmap});
  const pipeline = device.createRenderPipeline({layout: 'auto',
    vertex: {module, entryPoint: 'vertex'}, fragment: {module, entryPoint: 'fragment', targets: [{format}]}});

  function generateLevels(texture, count) {
    const commands = device.createCommandEncoder();
    for (let level = 1; level < count; level++) {
      const source = texture.createView({baseMipLevel: level - 1, mipLevelCount: 1});
      const target = texture.createView({baseMipLevel: level, mipLevelCount: 1});
      const bindings = device.createBindGroup({layout: pipeline.getBindGroupLayout(0), entries: [
        {binding: 0, resource: source}, {binding: 1, resource: linear},
      ]});
      const pass = commands.beginRenderPass({colorAttachments: [
        {view: target, loadOp: 'clear', storeOp: 'store'},
      ]});
      pass.setPipeline(pipeline);
      pass.setBindGroup(0, bindings);
      pass.draw(3);
      pass.end();
    }
    device.queue.submit([commands.finish()]);
  }

  return map => {
    const image = map?.image;
    const external = image && !image.data && image.width && image.height;
    const width = external ? image.width : 1, height = external ? image.height : 1;
    const levels = map?.generateMipmaps === false ? 1 : 1 + Math.floor(Math.log2(Math.max(width, height)));
    const texture = device.createTexture({size: [width, height], format, mipLevelCount: levels,
      usage: GPUTextureUsage.COPY_DST | GPUTextureUsage.TEXTURE_BINDING | GPUTextureUsage.RENDER_ATTACHMENT});
    if (external) {
      device.queue.copyExternalImageToTexture({source: image, flipY: map.flipY}, {texture}, [width, height]);
    } else {
      device.queue.writeTexture({texture}, new Uint8Array([255, 255, 255, 255]), {bytesPerRow: 4}, [1, 1]);
    }
    if (levels > 1) generateLevels(texture, levels);
    return texture.createView();
  };
}
