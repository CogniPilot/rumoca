import {labRuntime} from '../../modelica-gltf.mjs';
import {cockpitLighting,keyBank,KeyTravel,PanelAddress,surfaces,tapeHousing,transportKeys} from '../../gui-f16-deck.mjs';
import {sceneKit as T} from '../../frames.mjs';

// The aircraft display evaluator is built alongside the weather evaluator.
const source=new URL('../../assets/modelica-render/deck.wasm',import.meta.url);
const decode=new TextDecoder();

export async function aircraftPanel(read,signal) {
  const [response,runtime]=await Promise.all([fetch(source,{signal}),labRuntime()]);
  if (!response.ok) throw Error('Missing cockpit evaluator '+source.pathname);
  const names=new Map();
  function string(offset,size) {
    return decode.decode(new Uint8Array(api.memory.buffer,offset,size));
  }
  function instrument(offset,size) {
    const slot=offset*256+size;
    if(!names.has(slot))names.set(slot,string(offset,size));
    return read(names.get(slot));
  }
  const {instance:{exports:api}}=await WebAssembly.instantiate(await response.arrayBuffer(),{session:{instrument}});
  const state={layers:surfaces.map(()=>({}))};
  return {
    runtime,visor:api,
    transport(inputs,pressed) {
      const ptr=api.transport(...inputs,pressed);
      return new Float32Array(api.memory.buffer,ptr,8);
    },
    consoleKey(side,v){return api.console_key(side,v);},
    channel(receiver){return api.channel(receiver);},
    activate(id){return string(api.activate(id),api.key_size());},
    hold(id){return string(api.hold(id),api.key_size());},
    hint(id){return string(api.legend(id),api.legend_size(id));},
    update(hover,pressed,east,north,all,changed) {
      const distance=api.chart_distance(east,north);
      const ptr=api.compose(hover,pressed,distance,all,changed);
      // Read each layer immediately. A later WASM allocation can move this buffer.
      const bus=new Float32Array(api.memory.buffer,ptr,18+4*state.layers.length);
      state.gain=bus[12];state.contrast=bus[13];
      state.flood=bus[14];state.lamp=bus[15];
      for(let i=0,j=18;i<state.layers.length;i++,j+=4){
        const layer=state.layers[i];
        layer.brightness=bus[i];layer.paint=bus[j];layer.video=bus[j+1];
        layer.radius=bus[j+2];layer.angle=bus[j+3];
      }
      const lamps=new Float32Array(api.memory.buffer,api.lighting(),7*(keyBank.keys+keyBank.lamps)).slice();
      return {state,lamps,distance};
    },
    chart(world,east,north,range,angle,overlay){
      let i=0;
      while(api.layer_size(i) && string(api.layer_name(i),api.layer_size(i))!==world)i++;
      const ptr=api.draw_chart(i,east,north,range,angle,!!overlay);
      if(overlay){
        const {width,height}=overlay.canvas;
        const pixels=new Uint8ClampedArray(api.memory.buffer,ptr,width*height*4);
        overlay.putImageData(new ImageData(pixels,width,height),0,0);
        return overlay.canvas;
      }
      return new Uint8Array(api.memory.buffer,ptr,api.chart_bytes()).slice();
    },
    displayList(i,distance) {
      const ptr=api.draw_list(i,distance);
      return new Uint8Array(api.memory.buffer,ptr,api.list_bytes(i));
    },
    pixels(i,distance,width,height) {
      const ptr=api.draw(i,distance);
      // Allocating another surface can grow WASM memory before this upload.
      return {width,height,get data(){
        return new Uint8Array(api.memory.buffer,ptr,width*height*4);
      }};
    },
    paint(i,distance,screen) {
      const p=api.draw(i,distance);
      const {width,height}=screen.canvas;
      const pixels=new Uint8ClampedArray(api.memory.buffer,p,width*height*4);
      screen.putImageData(new ImageData(pixels,width,height),0,0);
    }
  };
}

function panelSlot(number,lens=false,transport=false) {
  const {keys,lamps}=keyBank;
  return PanelAddress({number,keys,lamps,transports:transportKeys.length,
    lens:Number(lens),transport:Number(transport)}).slot;
}

export function keyPart(name) {
  const suffix=name.slice(-keyBank.digits);
  if(suffix.length!==keyBank.digits || !/^\d+$/.test(suffix))return;
  const prefix=name.slice(0,-keyBank.digits);
  const number=Number(suffix);
  const ink=prefix===keyBank.legendPrefix;
  const lens=prefix===keyBank.lampPrefix;
  if(!ink && !lens && prefix!==keyBank.keyPrefix)return;
  const key=panelSlot(number,lens);
  if(key)return {key,ink,lens};
}

// Resolve each mechanical axis once. All draws reuse it against the rest pose.
function keyAxis(slot,ink,transport=false) {
  const {firstSwitch,lastSwitch}=keyBank;
  const {dy,dz}=KeyTravel({slot,firstSwitch,lastSwitch,legend:Number(ink),transport:Number(transport)});
  return new T.Vector3(0,dy,dz);
}

const transportSlots=transportKeys.map((_,index)=>panelSlot(index,false,true));

export function mountCassette(body,radio,targets,slots,signal) {
  if(!body||!radio?.motion)return;
  const find=name=>body.getObjectByName(name);
  const supply=find(tapeHousing.supply),takeUp=find(tapeHousing.takeUp),light=find(tapeHousing.indicator);
  if(!supply||!takeUp||!light)return;
  function bind(part,index) {
    part?.traverse(mesh=>{
      if(!mesh.isMesh)return;
      targets.push(mesh);
      slots.set(mesh,transportSlots[index]);
      mesh.userData.instrument=true;
    });
  }
  for(const part of [supply,takeUp,light,find(tapeHousing.window)])bind(part,0);
  const buttons=transportKeys.map(({mesh},i)=>{
    const key=find(mesh);
    bind(key,i);
    return key && {key,rest:key.position.clone()};
  });
  const reels=[supply,takeUp].map(mesh=>({mesh,rest:mesh.quaternion.clone()}));
  const axis=keyAxis(transportSlots[0],false,true);
  const original=light.material;
  light.material=original.clone();
  const {tapeRed,tapeGreen,tapeBlue}=cockpitLighting;
  light.material.emissive.setRGB(tapeRed,tapeGreen,tapeBlue);
  signal.addEventListener('abort',()=>{
    light.material.dispose();
    light.material=original;
    for(const {mesh,rest} of reels)mesh.quaternion.copy(rest);
    for(const b of buttons)if(b)b.key.position.copy(b.rest);
  },{once:true});
  return {
    hint(id){return transportKeys[transportSlots.indexOf(id)]?.hint;},
    activate(id){
      const index=transportSlots.indexOf(id);
      if(index<0)return false;
      radio.transport(index);
      return true;
    },
    draw(api,pressed){
      const index=transportSlots.indexOf(pressed);
      const values=api.transport(radio.motion(),index<0?0:index);
      reels.forEach(({mesh,rest},i)=>{
        mesh.quaternion.copy(rest);
        mesh.rotateY(values[i]);
      });
      buttons.forEach((b,i)=>{
        if(i && b)b.key.position.copy(b.rest).addScaledVector(axis,values[i+1]);
      });
      light.material.emissiveIntensity=values[7];
    },
  };
}

// A second UV set addresses the display evaluator's linear emission table.
// The same individual keys remain available for picking and other renderers.
function keyBatch(group,table) {
  const {mesh:first,previous}=group[0];
  const vertices=group.reduce((n,p)=>n+p.mesh.geometry.attributes.position.count,0);
  const indices=group.reduce((n,p)=>n+(p.mesh.geometry.index?.count??0),0);
  const finish=previous.clone();
  finish.emissive.setRGB(1,1,1);
  finish.emissiveIntensity=1;
  finish.emissiveMap=table;
  const batch=new T.BatchedMesh(group.length,vertices,indices,finish);
  batch.layers.mask=first.layers.mask;
  batch.name='Control buttons '+previous.name;
  batch.castShadow=first.castShadow;
  batch.receiveShadow=first.receiveShadow;
  batch.userData.instrument=true;
  batch.visible=false;
  for(const part of group){
    const geometry=part.mesh.geometry.clone();
    const uv=new T.Float32BufferAttribute(geometry.attributes.position.count*2,2);
    const column=(part.slot+.5)/table.image.width;
    for(let i=0;i<uv.count;i++)uv.setXY(i,column,.5);
    geometry.setAttribute('uv3',uv);
    part.batch=batch;
    part.id=batch.addGeometry(geometry);
    geometry.dispose();
  }
  first.parent.add(batch);
  return batch;
}

function buttonDraws(parts,signal) {
  if(T.native || !T.BatchedMesh)return ()=>{};
  const groups=new Map();
  for(const [slot,part] of parts.entries()){
    const {mesh,previous}=part;
    const key=[mesh.parent.id,previous.id,mesh.layers.mask,!!mesh.geometry.index,
      ...Object.keys(mesh.geometry.attributes).sort()].join('/');
    if(!groups.has(key))groups.set(key,[]);
    groups.get(key).push(part);
    part.slot=slot;
  }
  const grouped=[...groups.values()].filter(g=>g.length>1);
  if(!grouped.length)return ()=>{};
  const table=new T.DataTexture(new Float32Array(parts.length*4),parts.length,1,T.RGBAFormat,T.FloatType);
  table.channel=3;
  const batches=grouped.map(group=>keyBatch(group,table));
  const keys=grouped.flat();
  signal.addEventListener('abort',()=>{
    for(const part of keys)part.mesh.visible=true;
    for(const batch of batches){
      batch.removeFromParent();
      batch.material.dispose();
      batch.dispose();
    }
    table.dispose();
  },{once:true});
  return webgl=>{
    for(const batch of batches)batch.visible=webgl;
    for(const {batch,id,mesh,material,slot} of keys){
      mesh.visible=!webgl;
      if(!webgl)continue;
      material.emissive.toArray(table.image.data,4*slot);
      mesh.updateMatrix();
      batch.setMatrixAt(id,mesh.matrix);
    }
    if(webgl)table.needsUpdate=true;
  };
}

export function panelMeshes(body,signal) {
  const parts=[],targets=[],slots=new Map();
  body.traverse(mesh=>{
    if(!mesh.isMesh)return;
    if(/^Instrument (?:phosphorescent paint|pointer|dial)/.test(mesh.material?.name)){
      mesh.userData.instrument=true;
    }
    const part=keyPart(mesh.name);
    if(!part)return;
    const {ink,lens,key}=part;
    const previous=mesh.material;
    const material=previous.clone();
    material.emissiveIntensity=1;
    mesh.userData.instrument=true;
    mesh.material=material;
    const home=mesh.position.clone();
    parts.push({mesh,material,key,ink,home,previous,axis:keyAxis(key,ink)});
    if(!lens){targets.push(mesh);slots.set(mesh,key);}
    signal.addEventListener('abort',()=>{
      mesh.material=previous;
      mesh.position.copy(home);
      material.dispose();
    },{once:true});
  });
  const show=buttonDraws(parts,signal);
  function apply(lamps,webgl) {
    for(const {mesh,material,key,ink,home,axis} of parts){
      const i=(key-1)*7;
      material.emissive.fromArray(lamps,i+(ink?3:0));
      mesh.position.copy(home);
      if(lamps[i+6])mesh.position.addScaledVector(axis,lamps[i+6]);
    }
    show(webgl);
  }
  return {apply,targets,slots};
}
