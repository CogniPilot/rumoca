import {labRuntime} from './modelica-gltf.mjs';
import {sceneKit as T,sceneToEnu} from './frames.mjs';
import {threeMaterials} from './surface-appearance.mjs';
import {particleStreams} from './gui-f16-deck.mjs';
import {WakeLayout} from './generated/flight.mjs';
import {uploadColorImage} from './modelica-textures.mjs';

// A single atlas comes from the shared Modelica ParticleSample evaluator.
// Draw billboards in two passes so soft smoke still obscures hot particles.
function webglBatch(T,parent,{atlas,additive,data},signal){
  const geometry=new T.InstancedBufferGeometry().copy(new T.PlaneGeometry(1,1));
  const instances=new T.InstancedInterleavedBuffer(data,11).setUsage(T.DynamicDrawUsage);
  geometry.setAttribute('center',new T.InterleavedBufferAttribute(instances,3,0));
  geometry.setAttribute('params',new T.InterleavedBufferAttribute(instances,4,3));
  geometry.instanceCount=0;
  const material=new T.ShaderMaterial({
    uniforms:{atlas:{value:atlas}},depthWrite:false,transparent:true,
    blending:additive?T.AdditiveBlending:T.NormalBlending,
    vertexShader:threeMaterials.ParticleVertexStage,
    fragmentShader:threeMaterials.ParticleCoverageStage,
  });
  const mesh=new T.Mesh(geometry,material);
  mesh.name=additive?'Flashes and glints':'Smoke and vapor';
  mesh.frustumCulled=false;
  mesh.renderOrder=additive?10:9;
  parent.add(mesh);
  signal.addEventListener('abort',()=>{
    mesh.removeFromParent();geometry.dispose();material.dispose();
  },{once:true});
  return count=>{
    geometry.instanceCount=count;
    instances.clearUpdateRanges();
    instances.addUpdateRange(0,11*count);
    instances.needsUpdate=count>0;
  };
}

function batch(parent,atlas,additive,limit,signal){
  const node=new T.Object3D();
  const data=new Float32Array(limit*11);
  const draw={data,atlas,additive,count:0};
  node.userData.flightParticles=draw;
  parent.userData.flightEffects=true;
  parent.add(node);
  const update=!T.native && webglBatch(T,node,draw,signal);
  if(T.native)node.userData.webGLView=(gl,view,scope,scene,resources)=>{
    const sync=webglBatch(gl,view,{data,additive,atlas:resources.texture(atlas)},scope);
    return ()=>sync(draw.count);
  };
  let count=0;
  return {
    add(texture,p,size,opacity,angle){
      if(count>=limit)return;
      const i=11*count++;
      data[i]=p.x;
      data[i+1]=p.y;
      data[i+2]=p.z;
      data[i+3]=texture;
      data[i+4]=size;
      data[i+5]=opacity;
      data[i+6]=angle;
      data.fill(1,i+7,i+11);
    },
    copy(api,size,rows){
      size=Math.min(limit-count,size);
      if(!size)return;
      data.set(new Float32Array(api.memory.buffer,rows(),11*size),11*count);
      count+=size;
    },
    trails(api,time){
      this.copy(api,api.draw_trails(time,limit-count),api.trail_rows);
    },
    end(){
      node.visible=count>0;
      draw.count=count;
      if(update)update(count);
      count=0;
    },
    dispose(){node.removeFromParent();}
  };
}

export function atmosphere(parent,api,bytes,signal){
  const atlas=new T.DataTexture(bytes,96,6*96,T.RGBAFormat);
  atlas.colorSpace=T.SRGBColorSpace;
  atlas.magFilter=atlas.minFilter=T.LinearFilter;
  atlas.needsUpdate=true;
  const cold=batch(parent,atlas,false,12000,signal),hot=batch(parent,atlas,true,1600,signal);
  const point=new T.Vector3();
  const trails=new Map();
  const streams=new Map();
  for(const [index,stream] of particleStreams.entries()){
    for(const name of [stream.event,stream.also]){
      if(!name)continue;
      if(!streams.has(name))streams.set(name,[]);
      streams.get(name).push({index,ember:stream.ember,batch:stream.additive?hot:cold});
    }
  }
  let time=-1;
  function emit(name,id,age,source,velocity,ember){
    const layers=streams.get(name);
    if(!layers)return;
    for(const layer of layers){
      const point=layer.ember?ember:source;
      if(!point)continue;
      const count=api.draw_stream(layer.index,age,id,...point,...velocity);
      layer.batch.copy(api,count,api.stream_rows);
    }
  }
  const layouts=[WakeLayout({motor:0}),WakeLayout({motor:1})];
  const still=[0,0,0];
  function sample(name,point,id){
    emit(name,id,0,sceneToEnu(point),still);
  }
  // A source keeps its identity across seat changes. The deck runtime owns
  // the retained path and returns a contiguous batch of visible billboards.
  function trail(id,kind,pos,strength,start){
    if(!trails.has(id))trails.set(id,trails.size);
    const p=start?.origin;
    api.trail_point(trails.get(id),kind,time,pos.x,pos.y,pos.z,strength,
      p ? start.age : -1,start?.id??0,p?.[0]??0,p?.[1]??0,p?.[2]??0);
  }
  // Fire moves with the emitter. Only smoke is deposited into the world.
  function wake(id,origin,rotation,seed,level,speed,shot){
    const motor=shot?1:0;
    const {steps,smokeSample,flameLayer,glowDiameter}=layouts[motor];
    for(let i=0;i<=steps;i++){
      const ptr=api.wake_sample(time,motor,i/steps,seed,level,speed);
      const [forward,left,up,size,opacity,angle,smoke,glow]=new Float32Array(api.memory.buffer,ptr,9);
      if(i===0 && glow>0)hot.add(-2,origin,glowDiameter,glow,angle);
      if(i===0 && !opacity && !smoke){
        if(shot?.smoke>0)trail(id,motor,origin,shot.smoke,shot);
        return;
      }
      point.set(forward,up,-left).applyQuaternion(rotation).add(origin);
      if(opacity>0)hot.add(flameLayer,point,size,opacity,angle);
      if(i===smokeSample && smoke>0)trail(id,motor,point,shot?.smoke??smoke,shot);
    }
  }
  signal.addEventListener('abort',()=>{
    trails.clear();api.clear_trails();cold.dispose();hot.dispose();atlas.dispose();
  },{once:true});
  return {
    begin(t){
      if(t<time){trails.clear();api.clear_trails();}
      time=t;
    },
    sample,trail,wake,
    end(events){
      cold.trails(api,time);
      for(const e of events)emit(e.kind,e.id,time-e.time,e.position,e.velocity,e.ember);
      cold.end();hot.end();
    }
  };
}

// Both ray and raster draw into the displayed colour and test against the
// nearest opaque surface. Keep sampler, vertex and instance data on the GPU.
async function flightPipelines(device,format,count,signal){
  const source=await fetch(new URL('./assets/modelica-render/FlightBindings.wgsl',import.meta.url),{signal});
  if(!source.ok)throw Error('Unable to load aircraft effect bindings');
  const module=device.createShaderModule({label:'Modelica aircraft effects',code:await source.text()});
  const {VERTEX,FRAGMENT}=GPUShaderStage;
  const group=device.createBindGroupLayout({entries:[
    {binding:0,visibility:VERTEX|FRAGMENT,buffer:{}},
    {binding:1,visibility:FRAGMENT,texture:{}},
    {binding:2,visibility:FRAGMENT,sampler:{}},
  ]});
  const layout=device.createPipelineLayout({bindGroupLayouts:[group]});
  const pipeline=(entryPoint,buffer,fragment,primitive,blend)=>device.createRenderPipelineAsync({
    layout,vertex:{module,entryPoint,buffers:[buffer]},fragment:{module,entryPoint:fragment,targets:[{format,blend}]},
    primitive,multisample:{count},depthStencil:{format:'depth32float',depthWriteEnabled:false,depthCompare:'greater'},
  });
  const xyz={shaderLocation:0,format:'float32x3',offset:0};
  const sprites=additive=>pipeline('flight_quad',{stepMode:'instance',arrayStride:44,attributes:[
    xyz,{shaderLocation:1,format:'float32x4',offset:12},{shaderLocation:2,format:'float32x4',offset:28},
  ]},'flight_particle',{topology:'triangle-strip'},{
    color:{srcFactor:'src-alpha',dstFactor:additive?'one':'one-minus-src-alpha'},
    alpha:{srcFactor:'one',dstFactor:'one-minus-src-alpha'},
  });
  const [smoke,glow,heat]=await Promise.all([sprites(false),sprites(true),
    pipeline('flight_box',{arrayStride:12,attributes:[xyz]},'flight_heat',{cullMode:'back'})]);
  return {group,smoke,glow,heat};
}

function flightImages(device,layout,uniform){
  const sampler=device.createSampler({minFilter:'linear',magFilter:'linear'});
  const images=new WeakMap();
  function bind(texture){
    return device.createBindGroup({layout,entries:[
      {binding:0,resource:{buffer:uniform}},{binding:1,resource:texture.createView()},{binding:2,resource:sampler},
    ]});
  }
  function atlas(map){
    if(images.has(map))return images.get(map);
    const {width,height}=map.image;
    const size=[width,height];
    const texture=device.createTexture({size,format:'rgba8unorm',
      usage:GPUTextureUsage.TEXTURE_BINDING|GPUTextureUsage.COPY_DST|GPUTextureUsage.RENDER_ATTACHMENT});
    uploadColorImage(device.queue,{texture},map.image);
    map.addEventListener('dispose',()=>texture.destroy(),{once:true});
    const group=bind(texture);
    images.set(map,group);
    return group;
  }
  return {bind,atlas};
}

// Use a resolved snapshot to avoid sampling a render attachment while writing it.
function refractionPass(device,pipeline,images,samples){
  const geometry=new T.BoxGeometry();
  const vertices=geometry.attributes.position.array;
  const indices=new Uint32Array(geometry.index.array);
  const cube=device.createBuffer({size:vertices.byteLength,usage:GPUBufferUsage.VERTEX|GPUBufferUsage.COPY_DST});
  const faces=device.createBuffer({size:indices.byteLength,usage:GPUBufferUsage.INDEX|GPUBufferUsage.COPY_DST});
  device.queue.writeBuffer(cube,0,vertices);
  device.queue.writeBuffer(faces,0,indices);
  geometry.dispose();
  let snapshot,group;
  return (encoder,texture,view,depth)=>{
    const {width,height,format}=texture;
    if(snapshot?.width!==width||snapshot.height!==height){
      snapshot?.destroy();
      snapshot=device.createTexture({size:[width,height],format,usage:GPUTextureUsage.TEXTURE_BINDING|GPUTextureUsage.COPY_DST});
      group=images.bind(snapshot);
    }
    encoder.copyTextureToTexture({texture},{texture:snapshot},[width,height]);
    const resolveTarget=samples>1?texture.createView():undefined;
    const pass=encoder.beginRenderPass({
      colorAttachments:[{view,resolveTarget,loadOp:'load',storeOp:resolveTarget?'discard':'store'}],
      depthStencilAttachment:{view:depth,depthLoadOp:'load',depthStoreOp:'discard'},
    });
    pass.setPipeline(pipeline);
    pass.setBindGroup(0,group);
    pass.setVertexBuffer(0,cube);
    pass.setIndexBuffer(faces,'uint32');
    pass.drawIndexed(indices.length);
    pass.end();
  };
}

export async function flightDraws(device,format,samples,signal){
  const [{rasterProjection},pipelines]=await Promise.all([labRuntime(),flightPipelines(device,format,samples,signal)]);
  const frame=new Float32Array(56);
  const uniform=device.createBuffer({size:frame.byteLength,usage:GPUBufferUsage.UNIFORM|GPUBufferUsage.COPY_DST});
  const images=flightImages(device,pipelines.group,uniform);
  const packets=[],buffers=new WeakMap(),flares=new WeakMap(),point=new T.Vector3();
  let refraction;
  function lamp(sprite){
    let draw=flares.get(sprite);
    if(!draw){
      draw={atlas:sprite.material.map,data:new Float32Array(11),count:1,additive:true};
      flares.set(sprite,draw);
    }
    sprite.getWorldPosition(point).toArray(draw.data);
    draw.data.set([0,sprite.scale.x,sprite.material.opacity,0],3);
    sprite.material.color.toArray(draw.data,7);
    draw.data[10]=6;
    return draw;
  }
  function prepare(scene,camera){
    packets.length=0;
    if(!scene.userData.flightEffects)return false;
    let jet;
    scene.traverseVisible(object=>{
      if(!camera.layers.test(object.layers))return;
      const {flightParticles,aircraftFlare,jetHeat}=object.userData;
      if(flightParticles?.count)packets.push(flightParticles);
      if(aircraftFlare)packets.push(lamp(object));
      if(jetHeat)jet=object;
    });
    if(!jet&&!packets.length)return false;
    camera.matrixWorldInverse.toArray(frame);
    frame.set(rasterProjection(camera.projectionMatrix.elements,camera.near,camera.far,[]),16);
    if(jet){
      const {clock,power}=jet.userData.jetHeat;
      jet.matrixWorld.toArray(frame,32);
      jet.worldToLocal(point.copy(camera.position)).toArray(frame,48);
      frame[51]=clock.value;
      frame[52]=power.value;
    }
    device.queue.writeBuffer(uniform,0,frame);
    return !!jet;
  }
  function draw(pass){
    for(const packet of packets){
      const {data,count,atlas,additive}=packet;
      let buffer=buffers.get(packet);
      if(!buffer){
        buffer=device.createBuffer({size:data.byteLength,usage:GPUBufferUsage.VERTEX|GPUBufferUsage.COPY_DST});
        atlas.addEventListener('dispose',()=>buffer.destroy(),{once:true});
        buffers.set(packet,buffer);
      }
      device.queue.writeBuffer(buffer,0,data,0,count*11);
      pass.setPipeline(additive?pipelines.glow:pipelines.smoke);
      pass.setBindGroup(0,images.atlas(atlas));
      pass.setVertexBuffer(0,buffer);
      pass.draw(4,count);
    }
  }
  function refract(encoder,texture,color,depth){
    refraction??=refractionPass(device,pipelines.heat,images,samples);
    refraction(encoder,texture,color,depth);
  }
  return {prepare,draw,refract};
}
