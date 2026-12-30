import assert from 'node:assert/strict';
import {open} from 'node:fs/promises';
import {test} from 'node:test';
import {Group,Quaternion,Vector3} from '../viewer/vendor/three.module.mjs';
import {generateViews} from '../build-weather-runtime.mjs';
import {bindHinges} from '../viewer/linked-visual.mjs';
import {surfaces,keyBank,PanelGesture,tapeHousing,transportKeys} from '../viewer/gui-f16-deck.mjs';
import {keyPart} from '../viewer/worlds/city/flight-panel.mjs';

const visuals=new URL('../../../modelica/packs/RumPakStd/Entities/F16/Resources/Visualization/',import.meta.url);
generateViews(undefined, {meshesOnly:true});

async function gltf(file) {
  const stream=await open(new URL(file,visuals));
  try {
    const header=Buffer.alloc(20);
    await stream.read(header);
    assert.equal(header.toString('ascii',0,4),'glTF');
    const bytes=Buffer.alloc(header.readUInt32LE(12));
    await stream.read(bytes);
    return JSON.parse(bytes.toString('utf8'));
  }finally{
    await stream.close();
  }
}

test('F16.glb implements the display bus and every numbered key from the Modelica deck',async()=>{
  const {nodes,meshes}=await gltf('F16.glb');
  assert.equal(surfaces.length,6);
  assert.equal(new Set(surfaces.map(s=>s.mesh)).size,surfaces.length);
  for(const surface of surfaces){
    const items=nodes.filter(n=>n.name===surface.mesh);
    assert.equal(items.length,1,surface.mesh);
    assert.ok(surface.width>0 && surface.height>0);
    assert.ok(meshes[items[0].mesh].primitives.every(p=>Number.isInteger(p.attributes.TEXCOORD_0)));
  }
  assert.deepEqual(surfaces.filter(s=>s.transparent).map(s=>s.mesh),['HUDDisplay']);
  assert.equal(transportKeys.length,6);
  assert.equal(new Set(transportKeys.map(k=>k.mesh)).size,transportKeys.length);
  for(const key of transportKeys){
    assert.ok(key.hint.length);
    assert.equal(nodes.filter(n=>n.name===key.mesh).length,1,key.mesh);
  }
  for(const name of Object.values(tapeHousing)){
    assert.equal(nodes.filter(n=>n.name===name).length,1,name);
  }
  const pieces=nodes.filter(n=>n.mesh!=null&&n.name).map(n=>keyPart(n.name)).filter(Boolean);
  const controls=pieces.filter(p=>!p.lens && !p.ink);
  const lenses=pieces.filter(p=>p.lens);
  assert.deepEqual(controls.map(p=>p.key).sort((a,b)=>a-b),Array.from({length:keyBank.keys},(_,n)=>n+1));
  assert.deepEqual(lenses.map(p=>p.key).sort((a,b)=>a-b),Array.from({length:keyBank.lamps},(_,n)=>keyBank.keys+1+n));
});

test('each landing gear door carries its seal on the painted shell',async()=>{
  const {nodes,meshes,materials}=await gltf('F16.glb');
  const seals=nodes.filter(n=>n.mesh!=null).map(n=>({
    name:n.name, finishes:meshes[n.mesh].primitives.map(p=>materials[p.material].name),
  })).filter(m=>m.finishes.includes('Door edge seal'));
  assert.deepEqual(seals.map(m=>m.name).sort(),['Left main door','Nose door','Right main door']);
  for(const {name,finishes} of seals) {
    assert.ok(finishes.includes('Matte lower airframe paint'),name);
    assert.ok(finishes.includes('Gear enamel'),name);
  }
});

test('malformed, zero and out-of-range panel controls cannot address the lamp array',()=>{
  for(const name of ['DeckKey00','DeckKey000','DeckKey+01','DeckKey001-copy','DeckLegend099','DeckLamp003','AnyKey001']){
    assert.equal(keyPart(name),undefined,name);
  }
});

test('a short same-control release taps once and never repeats a held action',()=>{
  const gesture=changes=>PanelGesture({pressed:69,hit:69,held:0,
    startX:100,startY:50,endX:102,endY:54,tapRadius:keyBank.tapRadius,...changes}).selected;
  assert.equal(gesture({}),69);
  assert.equal(gesture({endX:103}),0);
  assert.equal(gesture({hit:68}),0);
  assert.equal(gesture({hit:0}),0);
  assert.equal(gesture({held:1}),0);
});

test('every exhaust leaf opens radially, with a metal shell and a separate pale inner liner', async()=>{
  const {nodes,meshes,materials}=await gltf('F16.glb');
  const leaves=nodes.filter(n=>n.name?.startsWith('NozzleLeaf_'));
  assert.equal(leaves.length,30);
  const body=new Group();
  for(const {name,children,extras,translation} of leaves){
    const parts=children.flatMap(i=>meshes[nodes[i].mesh].primitives.map(p=>materials[p.material]));
    const exterior=parts.find(m=>m?.name==='Heat-tinted titanium').pbrMetallicRoughness;
    const liner=parts.find(m=>m?.name==='Nozzle ceramic liner').pbrMetallicRoughness;
    assert.ok(exterior.metallicFactor>.8 && exterior.roughnessFactor<.35);
    assert.ok(liner.metallicFactor<.1 && liner.baseColorFactor[0]>.65);
    const pivot=new Group();
    pivot.name=name;
    pivot.position.fromArray(translation);
    pivot.userData=extras;
    body.add(pivot);
  }
  let opening=1,reads=0;
  const pose=bindHinges(body, name=>{
    assert.equal(name,'nozzleOpening');
    reads++;
    return opening;
  });
  pose();
  assert.equal(reads,1);
  for(const pivot of body.children){
    const out=new Vector3(pivot.position.x,pivot.position.y+.11,0).normalize();
    assert.ok(new Vector3(0,0,1).applyQuaternion(pivot.quaternion).dot(out)>.32,pivot.name);
  }
  opening=0;
  pose();
  for(const pivot of body.children)assert.ok(pivot.quaternion.equals(new Quaternion()));
  const glass=materials.find(m=>m.name==='Tinted canopy glazing');
  assert.equal(glass.alphaMode,'BLEND');
  assert.ok(glass.pbrMetallicRoughness.roughnessFactor<.15);
});

test('a shared hinge respects the rest pose, pauses on missing data and rejects an invalid axis',()=>{
  const joint=new Group();
  joint.rotation.x=.4;
  const rest=joint.quaternion.clone();
  joint.userData.rumocaHinge={signal:'travel',axis:[0,-2,0],angle:.5};
  let value=.5;
  const tick=bindHinges(joint,()=>value);
  tick();
  value=undefined;
  tick();
  assert.ok(joint.quaternion.equals(rest.clone().multiply(
    new Quaternion().setFromAxisAngle(new Vector3(0,1,0),-.25))));
  joint.userData.rumocaHinge.axis=[0,0,0];
  assert.throws(()=>bindHinges(joint,()=>0),/Invalid hinge/);
});

test('pointer projection uses the canvas bounds and keeps cockpit hints on a small screen',async()=>{
  const {PanelPointer,FlightStart}=await import('../viewer/generated/flight.mjs');
  const pointer={clientX:600,clientY:350,canvasX:100,canvasY:50,width:1000,height:600,
    viewportWidth:700,viewportHeight:390};
  assert.deepEqual(PanelPointer(pointer),{rayX:0,rayY:0,left:385,top:342});
  const corner=PanelPointer({...pointer,clientX:100,clientY:50,viewportWidth:220,viewportHeight:40});
  assert.deepEqual(corner,{rayX:-1,rayY:1,left:0,top:0});
  assert.equal(FlightStart({selected:1,choice:1}).destination,0);
  assert.equal(FlightStart({selected:2,choice:1}).destination,1);
});

test('the cockpit heat pass clears on the first crash frame',async()=>{
  const {ExhaustHeat}=await import('../viewer/generated/flight.mjs');
  assert.equal(ExhaustHeat({crashTime:-1,jetIntensity:.7}).heat,.7);
  assert.equal(ExhaustHeat({crashTime:0,jetIntensity:.7}).heat,0);
});

test('tower holds the selected recording through the reply and drops missed calls',async()=>{
  const {towerAudio}=await import('../viewer/worlds/city/flight-instruments.mjs');
  const values={towerTransmission:0,towerCall:1},prefs={pilotVoice:'Sarah',towerVoice:'Alloy',atcVolume:75};
  let time=0,onChannel=true;
  const radio=towerAudio(s=>s,key=>values[key],()=>time,{value:key=>prefs[key]},()=>onChannel);
  assert.equal(radio.message(),undefined);
  values.towerTransmission++;
  assert.match(radio.message(),/^Falcon One · Lafayette Tower/);
  assert.deepEqual(radio.emitters[0].sample(),{trigger:1,volume:.75});
  prefs.pilotVoice='Adam';
  assert.equal(radio.emitters[0].settings.clip,'audio/tower-takeoff-sarah-alloy.opus');
  time=6.4;
  assert.match(radio.message(),/^Falcon One/);
  time=6.415;
  assert.match(radio.message(),/^Tower · Runway/);
  values.towerCall=2;
  values.towerTransmission++;
  assert.equal(radio.emitters[1].sample().trigger,0);
  time=13.5;
  values.towerTransmission++;
  assert.equal(radio.emitters[1].sample().trigger,3);
  assert.equal(radio.emitters[1].settings.clip,'audio/tower-approach-alloy.opus');
  onChannel=false;
  values.towerTransmission++;
  assert.equal(radio.message(),undefined);
  onChannel=true;
  time=40;
  assert.equal(radio.message(),undefined);
  values.towerTransmission=1;
  values.towerCall=4;
  time=0;
  assert.equal(radio.emitters[3].sample().trigger,1);
  time=13.501;
  assert.equal(radio.message(),undefined);
  assert.equal(radio.emitters[3].sample().trigger,0);
});
