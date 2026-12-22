import {Matrix4} from './vendor/three.module.mjs';

// Diagnostic batches use the same geometry and camera in both browser renderers.
const shader = `
struct Batch {
    projection: mat4x4<f32>,
    tint: vec4<f32>,
};
@group(0) @binding(0) var<uniform> batch: Batch;
struct Vertex {
    @builtin(position) position: vec4<f32>,
    @location(0) color: vec3<f32>,
};
@vertex fn vertex(@location(0) position: vec3<f32>, @location(1) color: vec3<f32>) -> Vertex {
    var clip = batch.projection * vec4<f32>(position, 1.0);
    clip.z = 0.5 * (clip.z + clip.w);
    return Vertex(clip, color);
}
@fragment fn fragment(in: Vertex) -> @location(0) vec4<f32> {
    return vec4<f32>(pow(clamp(in.color * batch.tint.rgb, vec3<f32>(0.0), vec3<f32>(1.0)),
        vec3<f32>(1.0 / 2.2)), batch.tint.a);
}
`;

export function modelicaDiagnostics(device, format) {
  const module = device.createShaderModule({code: shader});
  const layout = device.createBindGroupLayout({entries: [
    {binding: 0, visibility: GPUShaderStage.VERTEX | GPUShaderStage.FRAGMENT, buffer: {type: 'uniform'}},
  ]});
  const pipelineLayout = device.createPipelineLayout({bindGroupLayouts: [layout]});
  function pipeline(topology) {
    return device.createRenderPipeline({layout: pipelineLayout,
      primitive: {topology},
      vertex: {module, entryPoint: 'vertex', buffers: [{arrayStride: 24, attributes: [
        {shaderLocation: 0, offset: 0, format: 'float32x3'},
        {shaderLocation: 1, offset: 12, format: 'float32x3'},
      ]}]},
      fragment: {module, entryPoint: 'fragment', targets: [{format, blend: {
        color: {srcFactor: 'src-alpha', dstFactor: 'one-minus-src-alpha'},
        alpha: {srcFactor: 'one', dstFactor: 'one-minus-src-alpha'},
      }}]},
    });
  }
  const line = pipeline('line-list'), points = pipeline('point-list');
  const cameraProjection = new Matrix4(), transform = new Matrix4();
  const uniforms = new Float32Array(20), batches = new WeakMap();

  function buffers(object, position) {
    let batch = batches.get(object);
    if (!batch) {
      const uniform = device.createBuffer({size: uniforms.byteLength, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST});
      const group = device.createBindGroup({layout, entries: [{binding: 0, resource: {buffer: uniform}}]});
      batch = {uniform, group, capacity: 0};
      batches.set(object, batch);
    }
    if (batch.capacity < position.count) {
      batch.vertices?.destroy();
      batch.capacity = position.count;
      batch.data = new Float32Array(6 * position.count);
      batch.vertices = device.createBuffer({size: batch.data.byteLength, usage: GPUBufferUsage.VERTEX | GPUBufferUsage.COPY_DST});
      batch.position = null;
    }
    return batch;
  }

  function draw(pass, object) {
    if (!object.isLineSegments && !object.isPoints) return;
    const {geometry, material} = object;
    const position = geometry.getAttribute('position'), color = geometry.getAttribute('color');
    if (!position) return;
    const {start, count} = geometry.drawRange;
    const length = Math.min(count, position.count - start);
    if (length <= 0) return;
    const batch = buffers(object, position);
    if (batch.position !== position || batch.version !== position.version ||
        batch.color !== color || batch.colorVersion !== color?.version ||
        batch.start !== start || batch.length !== length) {
      for (let i = start; i < start + length; i++) {
        const at = 6 * i;
        batch.data[at] = position.getX(i);
        batch.data[at + 1] = position.getY(i);
        batch.data[at + 2] = position.getZ(i);
        batch.data[at + 3] = color?.getX(i) ?? 1;
        batch.data[at + 4] = color?.getY(i) ?? 1;
        batch.data[at + 5] = color?.getZ(i) ?? 1;
      }
      device.queue.writeBuffer(batch.vertices, 24 * start, batch.data, 6 * start, 6 * length);
      Object.assign(batch, {position, version: position.version, color, colorVersion: color?.version, start, length});
    }
    transform.multiplyMatrices(cameraProjection, object.matrixWorld).toArray(uniforms);
    uniforms[16] = material.color?.r ?? 1;
    uniforms[17] = material.color?.g ?? 1;
    uniforms[18] = material.color?.b ?? 1;
    uniforms[19] = material.opacity ?? 1;
    device.queue.writeBuffer(batch.uniform, 0, uniforms);
    pass.setPipeline(object.isPoints ? points : line);
    pass.setBindGroup(0, batch.group);
    pass.setVertexBuffer(0, batch.vertices);
    pass.draw(length, 1, start);
  }

  return (target, scene, camera) => {
    scene.updateMatrixWorld();
    cameraProjection.multiplyMatrices(camera.projectionMatrix, camera.matrixWorldInverse);
    const commands = device.createCommandEncoder();
    const pass = commands.beginRenderPass({colorAttachments: [{view: target, loadOp: 'load', storeOp: 'store'}]});
    scene.traverseVisible(object => {
      if (camera.layers.test(object.layers)) draw(pass, object);
    });
    pass.end();
    device.queue.submit([commands.finish({label: 'Modelica diagnostics'})]);
  };
}
