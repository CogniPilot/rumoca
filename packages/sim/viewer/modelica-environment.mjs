import {Matrix4} from './vendor/three.module.mjs';

// WebGPU supplies the camera-ray inputs and depth attachment to the generated
// Modelica pixel model. Distances are in the same ENU frame as scene meshes.
const entryPoints = `
struct Camera {
    projection: mat4x4<f32>,
    inverse_projection: mat4x4<f32>,
    eye_and_tide: vec4<f32>,
    sun_and_time: vec4<f32>,
};
@group(0) @binding(0) var<uniform> camera: Camera;

struct ViewRay {
    @builtin(position) position: vec4<f32>,
    @location(0) clip_xy: vec2<f32>,
};

@vertex fn fullscreen(@builtin(vertex_index) vertex: u32) -> ViewRay {
    let corner = array<vec2<f32>, 3>(vec2<f32>(-1.0, -1.0), vec2<f32>(3.0, -1.0), vec2<f32>(-1.0, 3.0))[vertex];
    return ViewRay(vec4<f32>(corner, 1.0, 1.0), corner);
}

struct EnvironmentPixel {
    @location(0) color: vec4<f32>,
    @builtin(frag_depth) depth: f32,
};

@fragment fn environment(in: ViewRay) -> EnvironmentPixel {
    let eye = camera.eye_and_tide.xyz;
    let far = camera.inverse_projection * vec4<f32>(in.clip_xy, 1.0, 1.0);
    let ray = normalize(far.xyz / far.w - eye);
    let sample = rumoca_ocean(eye, ray, camera.sun_and_time.xyz, camera.eye_and_tide.w, camera.sun_and_time.w);
    if (sample.a <= 0.0) {
        return EnvironmentPixel(vec4<f32>(sample.rgb, 1.0), 1.0);
    }
    let clip = camera.projection * vec4<f32>(eye + sample.a * ray, 1.0);
    return EnvironmentPixel(vec4<f32>(sample.rgb, 1.0), clamp(0.5 * (clip.z / clip.w + 1.0), 0.0, 1.0));
}
`;

export async function createModelicaEnvironment(device, format, source) {
  const module = device.createShaderModule({label: 'Modelica Ocean environment', code: source + entryPoints});
  const pipeline = await device.createRenderPipelineAsync({
    layout: 'auto',
    vertex: {module, entryPoint: 'fullscreen'},
    fragment: {module, entryPoint: 'environment', targets: [{format}]},
    depthStencil: {format: 'depth24plus', depthCompare: 'less-equal', depthWriteEnabled: true},
  });
  const data = new Float32Array(40), inverse = new Matrix4();
  const cameraBuffer = device.createBuffer({size: data.byteLength, usage: GPUBufferUsage.UNIFORM | GPUBufferUsage.COPY_DST});
  const group = device.createBindGroup({layout: pipeline.getBindGroupLayout(0), entries: [
    {binding: 0, resource: {buffer: cameraBuffer}},
  ]});
  return {
    update(projection, camera, tide, sun, waveTime) {
      projection.toArray(data, 0);
      inverse.copy(projection).invert().toArray(data, 16);
      data.set(camera.matrixWorld.elements.slice(12, 15), 32);
      data[35] = tide;
      sun.toArray(data, 36);
      data[39] = waveTime;
      device.queue.writeBuffer(cameraBuffer, 0, data);
    },
    draw(pass) {
      pass.setPipeline(pipeline);
      pass.setBindGroup(0, group);
      pass.draw(3);
    },
  };
}
