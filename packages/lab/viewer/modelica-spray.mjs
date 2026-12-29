import {loadEarthShader} from './modelica-earth.mjs';
import {labRuntime} from './modelica-gltf.mjs';

// Mesh instances and water-release records use the same reversed-depth camera.
export async function modelicaSpray(device, format, sampleCount, earth, release, signal) {
  const [{rasterProjection},bindingsSource]=await Promise.all([
    labRuntime(),loadEarthShader(signal,['SprayBindings']),
  ]);
  const module=device.createShaderModule({
    label:'Modelica water spray',code:[earth,release.source,bindingsSource].join('\n'),
  });
  const attributes = [4, 4, 2].map((size, shaderLocation) => ({arrayStride: 4 * size, stepMode: 'instance',
    attributes: [{shaderLocation, offset: 0, format: 'float32x' + size}]}));
  const build = (prefix, buffers) => device.createRenderPipelineAsync({layout: 'auto',
    vertex: {module, entryPoint: prefix+'vertex', buffers},
    fragment: {module, entryPoint: prefix+'fragment', targets: [{format, blend: {
      color: {srcFactor: 'src-alpha', dstFactor: 'one-minus-src-alpha'}, alpha: {srcFactor: 'one', dstFactor: 'one-minus-src-alpha'},
    }}]},
    multisample: {count: sampleCount},
    depthStencil: {format: 'depth32float', depthCompare: 'greater-equal', depthWriteEnabled: false},
  });
  const [pipeline, stem] = await Promise.all([build('', attributes), build('stem_', [])]);
  const cached = new WeakMap(), frame = new Float32Array(44);
  const buffer = device.createBuffer({size:frame.byteLength,usage:GPUBufferUsage.UNIFORM|GPUBufferUsage.COPY_DST});
  const bindings = device.createBindGroup({layout:stem.getBindGroupLayout(0),entries:[
    {binding:0, resource:{buffer}}, {binding:1, resource:release.resource},
  ]});
  signal?.addEventListener('abort',()=>buffer.destroy(),{once:true});

  function draw(pass,camera,meshes,height,world) {
    if(!meshes.length && !release.spray)return;
    camera.matrixWorldInverse.toArray(frame);
    frame.set(rasterProjection(camera.projectionMatrix.elements,camera.near,camera.far,[]),16);
    camera.position.toArray(frame,32);
    frame[35]=Number(Boolean(world.clouds?.storm));
    const sun=world.sun;
    frame[36]=sun?.x??0;
    frame[37]=sun?.y??0;
    frame[38]=sun?.z??0;
    frame[40]=height;
    if(meshes.length)drawMeshes(pass,meshes);
    if(!release.spray)return;
    device.queue.writeBuffer(buffer,0,frame);
    pass.setPipeline(stem);
    pass.setBindGroup(0,bindings);
    pass.draw(6,4*96);
  }

  function drawMeshes(pass,meshes) {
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
      frame[39] = material.uniforms.clock.value;
      frame[41] = Number(Boolean(material.defines.BOW_DROPLETS));
      device.queue.writeBuffer(entry.uniform, 0, frame);
      pass.setBindGroup(0, entry.bind);
      pass.draw(6, geometry.instanceCount);
    }
  }
  return {draw};
}
