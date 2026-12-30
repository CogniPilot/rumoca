import assert from 'node:assert/strict';
import {test} from 'node:test';
import {mountCassette,panelMeshes} from '../viewer/worlds/city/flight-panel.mjs';
import * as Three from '../viewer/vendor/three.module.mjs';
import {cloudVolume, cloudField, cloudLayer} from '../viewer/earth-clouds.mjs';
import {skyDome} from '../viewer/earth-dome.mjs';
import {reflectionKey} from '../viewer/generated/scene-projections.mjs';
import {Group, PerspectiveCamera, Scene} from '../viewer/vendor/three.module.mjs';
import {mountFleetEffects,mountFlightEffects} from '../viewer/worlds/city/flight-effects.mjs';
import {deckLights} from '../viewer/worlds/city/flight-lights.mjs';
import {fleetFlow} from '../viewer/match-step.mjs';
import {earthFrame} from '../viewer/modelica-earth.mjs';
import {cockpitLighting,contacts,deckShortcuts,keyBank,tapeHousing,transportKeys} from '../viewer/gui-f16-deck.mjs';
import volumes from '../viewer/vehicle-volumes.json' with {type:'json'};

test('the flow boxes follow Modelica power, aperture, view position and impact',()=>{
  const scene=new Scene(),airframe=new Group(),camera=new PerspectiveCamera();
  const lifetime=new AbortController();
  const state={crashTime:-1, ditchTime:-1, jetIntensity:.2, afterburner:0,
    wingVapor:1, transonicVapor:.5, shockSlope:10, nozzleOpening:.61, heightAboveAirport:8};
  scene.userData.cloudLight={sun:new Three.Vector3(0,1,-.04),moon:new Three.Vector3(0,0,2)};
  scene.add(airframe);
  const draw=mountFlightEffects(scene,airframe,lifetime.signal,name=>state[name],'Entities.F16.F16');
  const active=()=>airframe.children.filter(n=>n.visible).map(n=>n.material.uniforms.kind.value);
  draw(camera,1,0);
  assert.deepEqual(active(),[4]);
  const burner=airframe.children.find(n=>n.visible);
  assert.equal(burner.geometry.instanceCount,6);
  assert.equal(burner.renderOrder,-1);
  camera.position.z=20;
  state.afterburner=1;
  state.nozzleOpening=1;
  draw(camera,2,0);
  assert.deepEqual(active(),[4,0,1,3,3]);
  const nozzle=airframe.children.find(n=>n.material.uniforms.kind.value===0);
  const spec=volumes.find(v=>v.kind===0);
  assert.ok(Math.abs(nozzle.position.x+nozzle.scale.x/2-spec.forward)<1e-9);
  assert.equal(nozzle.scale.y,spec.height+spec.spreadGain);
  assert.equal(nozzle.material.uniforms.strength.value,spec.gain);
  const shock=airframe.children.find(n=>n.material.uniforms.kind.value===1);
  const compression=volumes.find(v=>v.kind===1);
  assert.equal(shock.scale.y,compression.height+compression.spreadLimit*compression.spreadGain);
  const key=shock.material.uniforms.sunlight.value;
  assert.ok(key.distanceTo(new Three.Vector3(0,.48,-.5))<1e-12);
  camera.position.z=compression.minEyeDistance;
  draw(camera,2,0);
  assert.equal(shock.visible,true);
  camera.position.z-=.01;
  draw(camera,2,0);
  assert.equal(shock.visible,false);
  const wingVapor=airframe.children.filter(n=>n.material.uniforms.kind.value===3);
  assert.equal(wingVapor[0].scale.z,-wingVapor[1].scale.z);
  state.crashTime=3;
  draw(camera,3.5,.5);
  assert.deepEqual(active(),[]);
  assert.ok(scene.children.some(m=>m.userData.flightVolume && m.visible));
  lifetime.abort();
  assert.equal(airframe.children.length,0);
  assert.deepEqual(scene.children,[airframe]);
});

test('land and water impacts use the presentation clock and clip at the same surface',()=>{
  const scene=new Scene(),airframe=new Group(),camera=new PerspectiveCamera();
  const life=new AbortController(),frame=earthFrame();
  airframe.position.set(13,42,-7);
  const state={crashTime:4,ditchTime:-1,heightAboveAirport:8};
  scene.add(airframe);
  const draw=mountFlightEffects(scene,airframe,life.signal,key=>state[key],'Entities.F16.F16');
  const impact=scene.children.find(n=>n.userData.flightVolume);
  const uniforms=impact.material.uniforms;
  draw(camera,4.5);
  assert.equal(uniforms.time.value,.5);
  assert.equal(uniforms.waterImpact.value,0);
  assert.equal(impact.position.x,13.8);
  assert.equal(impact.position.y,44.8);
  assert.equal(impact.position.z,-7);
  assert.ok(Math.abs(impact.scale.y/impact.scale.x-.94)<1e-12);
  assert.equal(impact.position.y+impact.scale.y*uniforms.floorY.value,34);
  const land=uniforms.strength.value;
  state.ditchTime=4;
  draw(camera,4,.5);
  assert.equal(impact.position.y,36.25);
  assert.equal(impact.position.y+impact.scale.y*uniforms.floorY.value,34);
  assert.ok(Math.abs(impact.scale.y/impact.scale.x-.48)<1e-12);
  assert.ok(uniforms.strength.value>0 && uniforms.strength.value<land);
  const data=frame(scene,camera,{earth:true},800,600);
  assert.equal(data[31],1);
  assert.equal(data[136],2);
  assert.equal(data[138],.5);
  assert.equal(data[139],Math.fround(uniforms.floorY.value));
  assert.equal(data[140],1);
  draw(camera,4,8);
  assert.equal(impact.visible,false);
  state.crashTime=-1;
  draw(camera,0);
  assert.equal(impact.visible,false);
  life.abort();
});

test('placed Earth reflections refresh with simulation time, storm strength and lighting',t=>{
  const lifetime=new AbortController(),uniforms={rain:{value:.1}},camera=new PerspectiveCamera();
  t.after(()=>lifetime.abort());
  const {water}=skyDome(Three,new Scene(),uniforms,lifetime.signal,true);
  const {width,height}=uniforms.skyMap.value.image;
  assert.deepEqual([width,height],[256,96]);
  let captures=0;
  const renderer={getRenderTarget:()=>null,setRenderTarget(){},render(){captures++;}};
  const draw=(time,key)=>water.update(renderer,time,key.join(':'),camera);
  const key=(east,low,middle,storm)=>Object.values(reflectionKey(east,.125,-.125,low,middle,.25,storm,12000));
  const sun=key(-.25,.4,.5,.1);
  assert.deepEqual(sun,[-25,13,-13,40,.5,.25,10,12000]);
  assert.deepEqual(sun,key(-.254,.404,.5,.104));
  assert.notDeepEqual(sun,key(-.25,.4,.501,.1));
  draw(0,sun);
  draw(.349,sun);
  assert.equal(captures,1);
  draw(.35,sun);
  const changed=key(-.256,.4,.5,.8);
  uniforms.rain.value=.8;
  draw(.35,changed);
  draw(0,changed);
  assert.equal(captures,4);
  draw(.074,changed);
  assert.equal(captures,4);
  draw(.075,changed);
  assert.equal(captures,5);
});

test('precipitation remains visible without a cloud deck and matches the Earth frame',t=>{
  const life=new AbortController(),scene=new Scene(),camera=new PerspectiveCamera(),frame=earthFrame();
  t.after(()=>life.abort());
  const uniforms={layers:{value:new Three.Vector3()}};
  const renderer={getRenderTarget:()=>null,setRenderTarget(){},render(){},
    getDrawingBufferSize:size=>size.set(800,600)};
  const draw=cloudLayer(scene,renderer,uniforms,life.signal);
  const home=[10,20,190,0,1,8,4,3], shelters=[[80,90,190,1,0,6,8,4],home];
  camera.position.set(9,191,-21);
  for(const [rain,snow,hail] of [[18,0,0],[0,2.2,0],[0,0,1],[0,0,0]]){
    const weather={rain,snow,hail,east:3,north:-2,low:0};
    draw(camera,'high',0,weather,shelters);
    const packed=frame(scene,camera,{weather,simulationTime:8,shelters},800,600);
    assert.equal(uniforms.shelterCount.value,Number(!!(rain||snow||hail)));
    assert.equal(packed[35],uniforms.shelterCount.value);
    if(packed[35]){
      assert.deepEqual([...uniforms.shelters.value.slice(0,8)],home);
      assert.deepEqual([...packed.slice(616,624)],home);
    }else assert.equal(packed.length,256);
    assert.equal(scene.children[0].visible,!!(rain||snow||hail));
    assert.deepEqual(uniforms.precipitation.value.toArray().map(Math.fround),[...packed.slice(240,243)]);
    assert.deepEqual(uniforms.precipitationWind.value.toArray(),[...packed.slice(25,27)]);
    assert.equal(packed[243],8);
  }
  const weather={rain:18,low:0};
  camera.position.set(9,230,-21);
  draw(camera,'high',0,weather,shelters);
  assert.equal(uniforms.shelterCount.value,0);
  assert.equal(frame(scene,camera,{weather,shelters},800,600)[35],0);
});

test('moisture matches the desktop texture',()=>{
  const {data}=cloudVolume();
  assert.deepEqual([...data.slice(0,6)],[78,143,6,204,33,190]);
  assert.deepEqual([...data.slice(-6)],[32,63,93,81,147,98]);
  assert.equal(data.reduce((sum,byte)=>sum+byte,0),33475885);
});

test('flight volumes share the sky field and release only a standalone field',()=>{
  for(const hasSky of [false,true]){
    const scene=new Scene(),lead=new Group(),peer=new Group();
    const local=new AbortController(),other=new AbortController(),model='Entities.F16.F16';
    const sky=hasSky?cloudField(Three):null;
    if(sky)scene.userData.cloudLight={clouds:{volume:sky}};
    scene.add(lead,peer);
    mountFlightEffects(scene,lead,local.signal,()=>0,model);
    mountFleetEffects(peer,other.signal,model);
    const materials=[...lead.children,...peer.children].map(mesh=>mesh.material);
    assert.equal(materials.length,volumes.length+volumes.filter(v=>v.fleet).length);
    const texture=materials[0].uniforms.vaporField.value;
    if(sky)assert.equal(texture,sky);
    assert.deepEqual(texture.image.data,cloudVolume().data);
    for(const material of materials){
      assert.equal(material.uniforms.vaporField.value,texture);
      assert.match(material.fragmentShader,/evRayPlan\(/);
      assert.match(material.fragmentShader,/evTransfer\(/);
      assert.equal('layerHeight' in material.uniforms,false);
    }
    let releases=0;
    texture.addEventListener('dispose',()=>releases++);
    local.abort();
    assert.equal(releases,0);
    other.abort();
    assert.equal(releases,hasSky?0:1);
    sky?.dispose();
  }
});

test('fleet snapshots select flow channels independently of instrument order',()=>{
  const channels={afterburner:0,unrelated:1,crashTime:2,jetIntensity:3,nozzleOpening:4,wingVapor:5};
  const sample=fleetFlow(channels);
  assert.deepEqual(sample([.65,42,-1,.8,.63,1]),{
    jetIntensity:.8,afterburner:.65,crashTime:-1,nozzleOpening:.63,
  });
  assert.deepEqual(fleetFlow({jetIntensity:1})([17,.2]),{jetIntensity:.2});
});

test('batched cockpit keys share display poses and lamp colors with the pickable meshes',()=>{
  const abort=new AbortController(), body=new Group();
  const geometry=new Three.BoxGeometry(), material=new Three.MeshStandardMaterial();
  const keys=[1,2].map(number=>{
    const mesh=new Three.Mesh(geometry,material);
    mesh.name='DeckKey00'+number;
    mesh.position.set(number,0,1);
    body.add(mesh);
    return mesh;
  });
  const deck=panelMeshes(body,abort.signal);
  const lights=Float32Array.of(.5,0,.25,0,0,0,.125,0,1,0,0,0,0,0);
  deck.apply(lights,true);
  const batch=body.children.find(child=>child.isBatchedMesh);
  const matrix=new Three.Matrix4();
  batch.getMatrixAt(0,matrix);
  assert.equal(matrix.elements[14],.875);
  assert.equal(batch.material.emissiveMap.channel,3);
  assert.deepEqual([...batch.material.emissiveMap.image.data],[.5,0,.25,0,0,1,0,0]);
  assert.equal(batch.geometry.attributes.uv3.getX(0),.25);
  assert.equal(batch.geometry.attributes.uv3.getX(geometry.attributes.position.count),.75);
  assert.equal(batch.material.onBeforeCompile,material.onBeforeCompile);
  assert.ok(batch.visible && keys.every(mesh=>!mesh.visible));
  deck.apply(lights,false);
  assert.ok(!batch.visible && keys.every(mesh=>mesh.visible));
  assert.equal(keys[0].position.z,matrix.elements[14]);
  assert.deepEqual(keys[1].material.emissive.toArray(),[0,1,0]);
  abort.abort();
  assert.deepEqual(body.children,keys);
  assert.ok(keys.every(mesh=>mesh.material===material && mesh.position.z===1));
});

test('console lettering stays fixed while bezel legends move with their key',()=>{
  const life=new AbortController(), body=new Group();
  const geometry=new Three.BoxGeometry(), material=new Three.MeshStandardMaterial();
  const lights=new Float32Array(7*93);
  for(const id of [64,65,92,93]){
    lights[7*id-1]=.125;
    for(const prefix of ['DeckKey','DeckLegend']){
      const mesh=new Three.Mesh(geometry,material);
      mesh.name=prefix+'0'+id;
      mesh.position.set(1,2,3);
      body.add(mesh);
    }
  }
  const deck=panelMeshes(body,life.signal);
  const at=name=>body.getObjectByName(name).position.toArray();
  for(let frame=0;frame<2;frame++){
    deck.apply(lights,false);
    for(const id of [64,93]){
      assert.deepEqual(at('DeckKey0'+id),[1,2,2.875]);
      assert.deepEqual(at('DeckLegend0'+id),[1,2,2.875]);
    }
    for(const id of [65,92]){
      assert.deepEqual(at('DeckKey0'+id),[1,1.875,3]);
      assert.deepEqual(at('DeckLegend0'+id),[1,2,3]);
    }
  }
  life.abort();
  for(const mesh of body.children)assert.deepEqual(mesh.position.toArray(),[1,2,3]);
});

test('cassette keys reuse their rest pose and lamp emission follows the transport',()=>{
  const life=new AbortController(), body=new Group();
  const geometry=new Three.BoxGeometry(), material=new Three.MeshStandardMaterial();
  for(const name of [...Object.values(tapeHousing),...transportKeys.map(k=>k.mesh)]){
    const mesh=new Three.Mesh(geometry,material);
    mesh.name=name;
    mesh.position.set(1,2,3);
    body.add(mesh);
  }
  const reel=body.getObjectByName(tapeHousing.supply);
  reel.rotateX(.3);
  const home=reel.quaternion.clone();
  const slots=new Map(),commands=[];
  const tape=mountCassette(body,{motion:()=>[],transport:i=>commands.push(i)},[],slots,life.signal);
  const play=body.getObjectByName(transportKeys[2].mesh), light=body.getObjectByName('DeckTapeLight');
  assert.equal(tape.activate(keyBank.keys+keyBank.lamps),false);
  for(const name of Object.values(tapeHousing)){
    const id=slots.get(body.getObjectByName(name));
    assert.equal(tape.hint(id),transportKeys[0].hint);
  }
  for(const key of transportKeys)assert.ok(tape.activate(slots.get(body.getObjectByName(key.mesh))));
  assert.deepEqual(commands,[0,1,2,3,4,5]);
  const api={transport:(_,index)=>{
    assert.equal(index,2);
    return [.25,0,0,.125,0,0,0,.5];
  }};
  tape.draw(api,slots.get(play));
  tape.draw(api,slots.get(play));
  const expected=home.clone().multiply(new Three.Quaternion().setFromAxisAngle(new Three.Vector3(0,1,0),.25));
  assert.ok(reel.quaternion.equals(expected));
  assert.deepEqual(play.position.toArray(),[1,1.875,3]);
  assert.deepEqual(light.material.emissive.toArray(),[1,.17,.003]);
  assert.equal(light.material.emissiveIntensity,.5);
  life.abort();
  assert.equal(light.material,material);
  assert.ok(reel.quaternion.equals(home));
  assert.deepEqual(play.position.toArray(),[1,2,3]);
});

test('cockpit lights and deck shortcuts preserve every exterior light at takeoff',()=>{
  const scene=new Scene(), camera=new PerspectiveCamera();
  const life=new AbortController(), pack=earthFrame();
  const {lamp,flood}=deckLights(scene,life.signal);
  const airframe=Float32Array.from({length:48},(_,i)=>i+1);
  scene.userData.beams={count:4,data:airframe};
  const frame=()=>pack(scene,camera,{earth:true},800,600);
  assert.equal(frame().length,256);
  assert.deepEqual(deckShortcuts.map(k=>[k.code,k.shift,k.button]),[['KeyI',true,69],['KeyI',false,88]]);
  const view=cockpitLighting;
  lamp.position.set(11,7,-3);
  lamp.target.position.set(12,7,-3);
  flood.position.copy(lamp.position);
  lamp.intensity=view.lampIntensity;
  flood.intensity=view.floodIntensity;
  const full=frame();
  assert.equal(full[30],6);
  assert.equal(full.length,616);
  assert.deepEqual(full.slice(72,120),airframe);
  assert.deepEqual([...full.slice(592,599)],[11,7,-3,Math.fround(view.lampRange),1,0,0]);
  assert.equal(full[599],Math.fround(Math.cos(view.lampAngle)));
  assert.ok(full[603]>full[599]);
  assert.deepEqual([...full.slice(604,612)],[11,7,-3,Math.fround(view.floodRange),0,0,0,-1]);
  assert.ok(full[613]>full[612] && full[613]>full[614]);
  life.abort();
  assert.equal(frame()[30],4);
  assert.equal(frame().length,256);
});

test('Earth frames carry every visible aircraft and retain the base layout after a match',()=>{
  const scene=new Scene(), camera=new PerspectiveCamera(60,2,.01,20000);
  const lifetime=new AbortController(), pack=earthFrame();
  const model='Entities.F16.F16', lead=new Group();
  const state={jetIntensity:.8,crashTime:-1,afterburner:.65,nozzleOpening:.65,
    wingVapor:1,transonicVapor:1,shockSlope:3};
  lead.position.z=-100;
  scene.add(lead);
  const local=mountFlightEffects(scene,lead,lifetime.signal,key=>state[key],model);
  const peers=Array.from({length:contacts.capacity-1},(_,i)=>{
    const body=new Group();
    body.position.set(5*i-15,0,-80);
    scene.add(body);
    const draw=mountFleetEffects(body,lifetime.signal,model);
    return {body,draw,outputs:{...state,afterburner:.1*(i+1)}};
  });
  const frame=()=>{
    local(camera,12,0);
    for(const {draw,outputs} of peers)draw(camera,12,outputs);
    return pack(scene,camera,{earth:true,simulationTime:12},1024,512);
  };
  const data=frame(), count=volumes.length+peers.length*volumes.filter(v=>v.fleet).length;
  assert.equal(data[31],count);
  assert.equal(data.length,256+24*(count-5));
  assert.equal(data[243],12);
  assert.deepEqual([...data.slice(252,254)],[1024,512]);
  const gain=volumes.find(v=>v.kind===0).gain;
  for(const [i,{outputs}] of peers.entries()){
    const duct=256+48*i, exhaust=duct+24;
    assert.equal(data[duct+16],4);
    assert.equal(data[exhaust+16],0);
    assert.ok(Math.abs(data[exhaust+17]-outputs.afterburner*gain)<1e-6);
    assert.equal(data[exhaust+18],12);
  }
  peers[0].body.position.x=10000;
  peers[1].outputs.crashTime=11;
  peers[2].outputs.afterburner=0;
  assert.equal(frame()[31],count-5);
  for(const {body} of peers)body.visible=false;
  const only=frame();
  assert.equal(only.length,256);
  assert.equal(only[31],5);
  lifetime.abort();
  assert.equal(pack(scene,camera,{},1024,512)[31],0);
});
