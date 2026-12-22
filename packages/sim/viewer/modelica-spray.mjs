// Draw the same ballistic parcels the simulation supplies to the WebGL view.
const sprayShader = `
struct Camera {
    projection: mat4x4<f32>,
    eye_and_storm: vec4<f32>,
    sun_and_time: vec4<f32>,
    pixels: vec4<f32>,
};
@group(0) @binding(0) var<uniform> camera: Camera;

struct Drop {
    @builtin(position) position: vec4<f32>,
    @location(0) uv: vec2<f32>,
    @location(1) alpha: f32,
    @location(2) tint: vec3<f32>,
};

fn path(origin: vec3<f32>, velocity: vec3<f32>, age: f32) -> vec3<f32> {
    return origin + age * (velocity - vec3<f32>(0.0, 0.0, 4.905 * age));
}

@vertex fn vertex(@builtin(vertex_index) index: u32, @location(0) origin: vec4<f32>,
    @location(1) launch: vec4<f32>, @location(2) water: vec2<f32>) -> Drop {
    let vertices = array<vec2<f32>, 6>(vec2<f32>(-1.0, 0.0), vec2<f32>(1.0, 0.0), vec2<f32>(-1.0, 1.0),
        vec2<f32>(-1.0, 1.0), vec2<f32>(1.0, 0.0), vec2<f32>(1.0, 1.0));
    let uv = vertices[index];
    let age = camera.sun_and_time.w - origin.w;
    let culled = Drop(vec4<f32>(2.0, 2.0, 2.0, 1.0), uv, 0.0, vec3<f32>(0.0));
    if (launch.w <= 0.0 || age < 0.0 || age > 2.0) { return culled; }
    let bow = camera.pixels.w > 0.0;
    let exposure = select(water.y, 0.004, bow);
    var tip = path(origin.xyz, launch.xyz, age);
    var base = path(origin.xyz, launch.xyz, max(0.0, age - exposure));
    if (max(tip.z, base.z) < water.x - 0.015 || (bow && tip.z < water.x)) { return culled; }
    tip.z = max(water.x, tip.z);
    base.z = max(water.x, base.z);
    let a = camera.projection * vec4<f32>(base, 1.0);
    let b = camera.projection * vec4<f32>(tip, 1.0);
    if (b.w <= 0.01 || a.w <= 0.01) { return culled; }
    let delta = (b.xy / b.w - a.xy / a.w) * camera.pixels.xy;
    let axis = normalize(delta + vec2<f32>(0.0001, 0.0));
    let normal = vec2<f32>(-axis.y, axis.x);
    let mist = select(0.0, smoothstep(0.01, 0.023, launch.w), bow);
    let radius = max(0.75, launch.w * (1.0 + 1.8 * age * mist) * camera.pixels.z / b.w);
    var clip = mix(a, b, uv.y);
    clip = vec4<f32>(clip.xy + (uv.x * normal + (2.0 * uv.y - 1.0) * axis) * radius * clip.w / camera.pixels.xy, clip.zw);
    clip.z = 0.5 * (clip.z + clip.w);
    let sun = camera.sun_and_time.xyz;
    let day = smoothstep(-0.12, 0.22, sun.z);
    let rim = pow(max(0.0, dot(normalize(tip - camera.eye_and_storm.xyz), sun)), 5.0);
    let tint = mix(vec3<f32>(0.16, 0.22, 0.31), vec3<f32>(0.88, 0.96, 1.0) * (1.0 + 0.44 * rim),
        day * (1.0 - 0.56 * camera.eye_and_storm.w));
    let alpha = mix(0.74, 0.39, mist) * exp(-1.21 * mist * age);
    return Drop(clip, uv, alpha, tint);
}

@fragment fn fragment(in: Drop) -> @location(0) vec4<f32> {
    let radius = length(vec2<f32>(in.uv.x, 2.0 * in.uv.y - 1.0));
    let alpha = in.alpha * (1.0 - smoothstep(0.0, 1.0, radius));
    return vec4<f32>(in.tint, alpha);
}
`;

export async function modelicaSpray(device, format, sampleCount) {
  const module = device.createShaderModule({label: 'Modelica water spray', code: sprayShader});
  const attributes = [4, 4, 2].map((size, shaderLocation) => ({arrayStride: 4 * size, stepMode: 'instance',
    attributes: [{shaderLocation, offset: 0, format: 'float32x' + size}]}));
  const pipeline = await device.createRenderPipelineAsync({layout: 'auto',
    vertex: {module, entryPoint: 'vertex', buffers: attributes},
    fragment: {module, entryPoint: 'fragment', targets: [{format, blend: {
      color: {srcFactor: 'src-alpha', dstFactor: 'one-minus-src-alpha'}, alpha: {srcFactor: 'one', dstFactor: 'one-minus-src-alpha'},
    }}]},
    multisample: {count: sampleCount},
    depthStencil: {format: 'depth24plus', depthCompare: 'less-equal', depthWriteEnabled: false},
  });
  const cached = new WeakMap(), frame = new Float32Array(28);
  return function drawSpray(pass, meshes, viewFrame, width, height, fieldOfView, storm) {
    if (!meshes.length) return;
    frame.set(viewFrame.subarray(0, 16));
    frame.set(viewFrame.subarray(24, 27), 16);
    frame[19] = Number(Boolean(storm));
    frame.set(viewFrame.subarray(20, 23), 20);
    frame.set([width, height, height / Math.tan(fieldOfView * Math.PI / 360)], 24);
    pass.setPipeline(pipeline);
    for (const {geometry, material} of meshes) {
      const source = [geometry.attributes.origin, geometry.attributes.launch, geometry.attributes.water];
      let entry = cached.get(geometry);
      if (!entry) {
        const buffers = source.map(attribute => device.createBuffer({size: attribute.array.byteLength,
          usage: GPUBufferUsage.VERTEX | GPUBufferUsage.COPY_DST}));
        const uniform = device.createBuffer({size: frame.byteLength, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST});
        const bind = device.createBindGroup({layout: pipeline.getBindGroupLayout(0), entries: [
          {binding: 0, resource: {buffer: uniform}},
        ]});
        entry = {buffers, uniform, bind, versions: []};
        geometry.addEventListener('dispose', () => {
          for (const buffer of buffers) buffer.destroy();
          uniform.destroy();
          cached.delete(geometry);
        });
        cached.set(geometry, entry);
      }
      for (const [index, attribute] of source.entries()) {
        if (entry.versions[index] !== attribute.version) {
          device.queue.writeBuffer(entry.buffers[index], 0, attribute.array);
          entry.versions[index] = attribute.version;
        }
        pass.setVertexBuffer(index, entry.buffers[index]);
      }
      frame[23] = material.uniforms.clock.value;
      frame[27] = Number(Boolean(material.defines.BOW_DROPLETS));
      device.queue.writeBuffer(entry.uniform, 0, frame);
      pass.setBindGroup(0, entry.bind);
      pass.draw(6, geometry.instanceCount);
    }
  };
}
