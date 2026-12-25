import {gpuFrameQueue} from './frame-queue.mjs';

const setInputs = (prefix, fields, value) => [...fields].map((axis, index) =>
  '    p[rumoca_p_' + prefix + axis + '] = ' + value(index) + ';').join('\n');

const entryPoints = `
@group(0) @binding(0) var<storage, read> data: array<f32>;

struct Vertex {
    @builtin(position) clip: vec4<f32>,
    @location(0) color: vec4<f32>,
};

@vertex fn vertex(@location(0) position: vec3<f32>, @location(1) normal: vec3<f32>,
    @builtin(instance_index) instance: u32) -> Vertex {
    let row = 12u + instance * 28u;
    var p: array<f32, rumoca_p_count>;
${setInputs("vertex", "XYZ", index => "position[" + index + "]")}
${setInputs("normal", "XYZ", index => "normal[" + index + "]")}
${setInputs("follow", "XYZWIJK", index => "data[" + index + "u]")}
${setInputs("node", "XYZWIJK", index => "data[row + " + (4 + index) + "u]")}
${setInputs("parent", "XYZWIJK", index => "data[row + " + (11 + index) + "u]")}
${setInputs("model", "XYZWIJK", index => "data[row + " + (18 + index) + "u]")}
    p[rumoca_p_azimuth] = data[7u];
    p[rumoca_p_elevation] = data[8u];
    p[rumoca_p_range] = data[9u];
    p[rumoca_p_aspect] = data[10u];
    p[rumoca_p_assetScale] = data[row + 25u];
    p[rumoca_p_useGltf] = data[row + 26u];
    let y = rumoca_evaluate(p, 0.0);
    let clip = vec4<f32>(y[rumoca_y_clipX], y[rumoca_y_clipY], y[rumoca_y_clipZ], y[rumoca_y_clipW]);
    let color = vec3<f32>(data[row], data[row + 1u], data[row + 2u]);
    return Vertex(clip, vec4<f32>(color * y[rumoca_y_light], data[row + 3u]));
}

@fragment fn fragment(in: Vertex) -> @location(0) vec4<f32> {
    return vec4<f32>(pow(max(in.color.rgb, vec3<f32>(0.0)), vec3<f32>(1.0 / 2.2)), in.color.a);
}
`;

function upload(device, data, usage) {
  // A GPU index buffer can contain an odd number of 16-bit indices.
  const buffer = device.createBuffer({size: Math.ceil(data.byteLength / 4) * 4, usage, mappedAtCreation: true});
  new Uint8Array(buffer.getMappedRange()).set(new Uint8Array(data.buffer, data.byteOffset, data.byteLength));
  buffer.unmap();
  return buffer;
}

function uploadPart(device, {position, normal, triangle}, index) {
  const vertices = new Float32Array(position.length * 2);
  for (let i = 0; i < position.length; i += 3) {
    vertices.set(position.subarray(i, i + 3), 2 * i);
    vertices.set(normal.subarray(i, i + 3), 2 * i + 3);
  }
  return {vertices: upload(device, vertices, GPUBufferUsage.VERTEX),
    triangles: upload(device, triangle, GPUBufferUsage.INDEX),
    format: triangle instanceof Uint16Array ? 'uint16' : 'uint32', count: triangle.length, index};
}

export async function openModelicaViewport(canvas, source, parts, signal) {
  const adapter = await navigator.gpu?.requestAdapter({powerPreference: 'high-performance'});
  if (!adapter) throw new Error('Modelica needs a WebGPU adapter.');
  const device = await adapter.requestDevice();
  if (signal.aborted) {
    device.destroy();
    signal.throwIfAborted();
  }
  signal.addEventListener('abort', () => device.destroy(), {once: true});
  const context = canvas.getContext('webgpu');
  const format = navigator.gpu.getPreferredCanvasFormat();
  context.configure({device, format, alphaMode: 'premultiplied'});
  const module = device.createShaderModule({label: 'Modelica viewport', code: source + entryPoints});
  const errors = (await module.getCompilationInfo()).messages.filter(message => message.type === 'error');
  if (errors.length) throw new Error(errors.map(error => error.message).join('\n'));
  const bindLayout = device.createBindGroupLayout({entries: [{
    binding: 0, visibility: GPUShaderStage.VERTEX, buffer: {type: 'read-only-storage'},
  }]});
  const layout = device.createPipelineLayout({bindGroupLayouts: [bindLayout]});
  const pipeline = (depthWriteEnabled, blend) => device.createRenderPipelineAsync({
    layout, vertex: {module, entryPoint: 'vertex', buffers: [{arrayStride: 24, attributes: [
      {shaderLocation: 0, offset: 0, format: 'float32x3'}, {shaderLocation: 1, offset: 12, format: 'float32x3'},
    ]}]},
    fragment: {module, entryPoint: 'fragment', targets: [{format, blend}]},
    depthStencil: {format: 'depth24plus', depthWriteEnabled, depthCompare: 'less-equal'},
  });
  const [opaque, translucent] = await Promise.all([pipeline(true), pipeline(false, {
    color: {srcFactor: 'src-alpha', dstFactor: 'one-minus-src-alpha'},
    alpha: {srcFactor: 'one', dstFactor: 'one-minus-src-alpha'},
  })]);
  const draws = parts.map((part, index) => uploadPart(device, part, index));
  const opaqueDraws = draws.filter(({index}) => parts[index].color[3] >= 1);
  const translucentDraws = draws.filter(({index}) => parts[index].color[3] < 1);
  const data = new Float32Array(12 + parts.length * 28);
  parts.forEach((part, i) => {
    const row = 12 + i * 28;
    data.set(part.color, row);
    data.set(part.local, row + 4);
    data.set(part.parent, row + 11);
    data.set([part.scale ?? 1, Number(part.slot >= 0)], row + 25);
  });
  const storage = device.createBuffer({size: data.byteLength, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST});
  const bindings = device.createBindGroup({layout: bindLayout, entries: [{binding: 0, resource: {buffer: storage}}]});
  const frames = gpuFrameQueue(device.queue);
  let depth;
  return {
    lost: device.lost,
    /** Draws the scene, unless the GPU is behind; returns whether it drew. */
    draw(root, poses, view) {
      const ratio = Math.min(devicePixelRatio, 1.5);
      const width = Math.max(1, Math.round(canvas.clientWidth * ratio));
      const height = Math.max(1, Math.round(canvas.clientHeight * ratio));
      if (!depth || canvas.width !== width || canvas.height !== height) {
        canvas.width = width;
        canvas.height = height;
        depth?.destroy();
        depth = device.createTexture({size: [width, height], format: 'depth24plus', usage: GPUTextureUsage.RENDER_ATTACHMENT});
        // A resized canvas is blank, so its next frame is always drawn.
        frames.clear();
      }
      if (!frames.ready()) return false;
      data.set(root, 0);
      data.set(view, 7);
      data[10] = width / height;
      for (const [index, part] of parts.entries())
        data.set(poses[part.slot] ?? [0, 0, 0, 1, 0, 0, 0], 12 + index * 28 + 18);
      device.queue.writeBuffer(storage, 0, data);
      const commands = device.createCommandEncoder();
      const pass = commands.beginRenderPass({
        colorAttachments: [{view: context.getCurrentTexture().createView(),
          clearValue: {r: 0.55, g: 0.66, b: 0.72, a: 1}, loadOp: 'clear', storeOp: 'store'}],
        depthStencilAttachment: {view: depth.createView(), depthClearValue: 1, depthLoadOp: 'clear', depthStoreOp: 'discard'},
      });
      pass.setBindGroup(0, bindings);
      for (const [renderPipeline, batch] of [[opaque, opaqueDraws], [translucent, translucentDraws]]) {
        pass.setPipeline(renderPipeline);
        for (const draw of batch) {
          const part = parts[draw.index];
          if (part.slot >= 0 && !poses[part.slot]) continue;
          pass.setVertexBuffer(0, draw.vertices);
          pass.setIndexBuffer(draw.triangles, draw.format);
          pass.drawIndexed(draw.count, 1, 0, 0, draw.index);
        }
      }
      pass.end();
      device.queue.submit([commands.finish()]);
      frames.submitted();
      return true;
    },
  };
}
