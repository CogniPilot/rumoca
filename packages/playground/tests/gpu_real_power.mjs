// Hardware regression for BinaryOp::Pow with a runtime exponent and base.
export async function checkRealPower() {
  const compiler = await import("/packages/rumoca/dist/release-full-web/rumoca_bind_wasm.js");
  await compiler.default();
  const source = "model PowerProbe input Real base, exponent; output Real y=base^exponent; end PowerProbe;";
  const {wgsl} = JSON.parse(compiler.prepare_gpu_value_function(source, "PowerProbe"));
  const adapter = await navigator.gpu.requestAdapter({powerPreference: "high-performance"})
    ?? await navigator.gpu.requestAdapter();
  const device = await adapter.requestDevice();
  try {
    const cases = [[-2, 3, -8], [-2, 2, 4], [-2, -3, -0.125], [-1, 16777216, 1],
      [-3, 0, 1], [0, 0, 1], [0, 2, 0], [4, 0.5, 2]];
    const module = device.createShaderModule({code: wgsl + `
      @group(0) @binding(0) var<storage,read> samples: array<vec2<f32>>;
      @group(0) @binding(1) var<storage,read_write> answers: array<f32>;
      @compute @workgroup_size(1) fn main(@builtin(global_invocation_id) id: vec3<u32>) {
        let p = samples[id.x];
        answers[id.x] = rumoca_evaluate(array<f32, 2>(p.x, p.y), 0.0)[0];
      }`});
    const pipeline = await device.createComputePipelineAsync({layout: "auto", compute: {module, entryPoint: "main"}});
    const size = cases.length * 4;
    const inputs = device.createBuffer({size: 2 * size, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_DST});
    const outputs = device.createBuffer({size, usage: GPUBufferUsage.STORAGE | GPUBufferUsage.COPY_SRC});
    const readback = device.createBuffer({size, usage: GPUBufferUsage.MAP_READ | GPUBufferUsage.COPY_DST});
    device.queue.writeBuffer(inputs, 0, new Float32Array(cases.flatMap(([base, exponent]) => [base, exponent])));
    const command = device.createCommandEncoder();
    const pass = command.beginComputePass();
    pass.setPipeline(pipeline);
    pass.setBindGroup(0, device.createBindGroup({layout: pipeline.getBindGroupLayout(0),
      entries: [inputs, outputs].map((buffer, binding) => ({binding, resource: {buffer}}))}));
    pass.dispatchWorkgroups(cases.length);
    pass.end();
    command.copyBufferToBuffer(outputs, 0, readback, 0, size);
    device.queue.submit([command.finish()]);
    await readback.mapAsync(GPUMapMode.READ);
    const answers = new Float32Array(readback.getMappedRange());
    return cases.every((row, i) => Math.abs(answers[i] - row[2]) < 1e-5);
  } finally {
    device.destroy();
  }
}
