import assert from 'node:assert/strict';
import {test} from 'node:test';
import * as T from '../viewer/vendor/three.module.mjs';
import {airframeDamage} from '../viewer/match-damage.mjs';
import {breakup} from '../viewer/match-breakup.mjs';
import {EffectFrame,ImpactEvent,ImpactMotion,SpectatorFrame} from '../viewer/generated/flight.mjs';
import {modelicaColorImage,uploadColorImage} from '../viewer/modelica-textures.mjs';

function aircraft(t){
  const session=new AbortController();
  t.after(()=>session.abort());
  const damage=airframeDamage([{nodes:['wing']}],session.signal);
  damage.texture(new Uint8Array(96*96*4*5));
  const body=new T.Group(),wing=new T.Group();
  body.position.set(300,900,-11);
  body.rotation.set(.8,1.1,-2.4);
  body.add(wing);
  wing.name='wing';
  const skin=new T.Mesh(new T.BoxGeometry(6,1,4),new T.MeshBasicMaterial());
  wing.add(skin);
  const draw=(holes,health=100,rewind=0)=>damage.draw({
    arena:{pilots:[{holes,components:[health]}]},bodies:[body]
  },rewind);
  return {body,wing,skin,draw};
}

function mark(x,from=3,to=-3){
  return {path:[[x,1,from],[x,1,to]],size:.08,rotation:1.4};
}

function close(spot,x,y,z){
  assert.ok(spot.position.distanceTo(new T.Vector3(x,y,z))<1e-7);
}

test('Only the first intersected surface gets paint, from either side of a banked aircraft',t=>{
  const {skin,wing,draw}=aircraft(t);
  const holes=[mark(1),mark(-2,-3,3)];
  draw(holes);
  draw(holes);
  assert.equal(skin.children.length,2);
  close(skin.children[0],1,.503,-1);
  close(skin.children[1],-2,-.503,-1);
  draw(holes,0);
  assert.equal(wing.visible,false);
  draw([]);
  assert.equal(wing.visible,true);
  assert.equal(skin.children.length,0);
});

test('A short segment, a near miss or hidden geometry cannot create an extra hole',t=>{
  const {body,skin,draw}=aircraft(t);
  const hidden=new T.Group();
  hidden.visible=false;
  hidden.position.y=1.5;
  hidden.add(skin.clone());
  body.add(hidden);
  draw([mark(1,3,.6),mark(8),mark(2,1,1),mark(.33)]);
  assert.equal(hidden.children[0].children.length,0);
  assert.equal(skin.children.length,1);
  close(skin.children[0],.33,.503,-1);
});

test('A proximity burst paints only the indicated side',t=>{
  const {skin,draw}=aircraft(t);
  draw([{location:[-.3,1.3,0],normal:[0,0,-1],size:.2,rotation:0}]);
  assert.equal(skin.children.length,1);
  close(skin.children[0],-.3,-.503,-1.3);
});

test('Modelica views upload just the RGBA8 impact layer, including transparent edges',t=>{
  const {skin,draw}=aircraft(t);
  draw([mark(0)]);
  const {map}=skin.children[0].material;
  const image=modelicaColorImage(map);
  const stride=96*96*4;
  assert.equal(image.data.byteOffset,4*stride);
  assert.equal(image.data.byteLength,stride);
  image.data.set([54,49,41,207],stride/2);
  const target={texture:{},origin:{z:3}};
  let uploaded;
  uploadColorImage({writeTexture(...args){uploaded=args;}},target,image,map.flipY);
  assert.deepEqual(uploaded,[target,image.data,{bytesPerRow:96*4},[96,96]]);
  assert.equal(uploaded[1][3],0);
  assert.equal(uploaded[1][stride/2+3],207);
  for(const data of [new Float32Array(stride),new Uint8Array(stride-1)]){
    assert.equal(modelicaColorImage({image:{...image,data}}),undefined);
  }
});

test('A scaled moving surface keeps the standoff in metres and a replay replaces equal counts',t=>{
  const {skin,wing,draw}=aircraft(t);
  skin.scale.set(2,4,1.5);
  draw([mark(1)]);
  const first=skin.children[0];
  close(first,.5,.50075,-2/3);
  wing.rotation.x=.84;
  wing.updateWorldMatrix(true,true);
  const expected=wing.localToWorld(new T.Vector3(1,2.003,-1));
  assert.ok(first.getWorldPosition(new T.Vector3()).distanceTo(expected)<1e-7);
  wing.rotation.x=0;
  draw([mark(-1)],100,1);
  assert.equal(first.parent,null);
  assert.equal(skin.children.length,1);
  close(skin.children[0],-.5,.50075,-2/3);
});

test('Only fresh surface strikes on the current pilot drive a camera impulse',()=>{
  const hit={id:4,seen:3,plane:1,focus:1,part:0,spark:1,burst:0};
  assert.deepEqual(ImpactEvent(hit),{selected:1,nextSeen:4});
  for(const other of [{focus:2},{seen:4},{part:-1,burst:1},{spark:0}]){
    assert.equal(ImpactEvent({...hit,...other}).selected,0);
  }
  assert.deepEqual(ImpactEvent({...hit,seen:7}),{selected:0,nextSeen:7});
  const motion={elapsed:3,started:2.5,strength:1,health:100,integrity:100,reduced:0,sharedView:0};
  assert.deepEqual(ImpactMotion(motion),{enabled:1,age:0.5});
  assert.equal(ImpactMotion({...motion,reduced:1}).enabled,0);
  assert.equal(ImpactMotion({...motion,sharedView:1}).enabled,0);
  assert.equal(ImpactMotion({...motion,strength:0}).enabled,0);
  assert.equal(ImpactMotion({...motion,strength:0,integrity:5}).enabled,1);
  const state={elapsed:5,previous:4,focus:1,previousFocus:0};
  assert.deepEqual(EffectFrame(state),{cut:1,rewind:0});
  assert.deepEqual(EffectFrame({...state,elapsed:0}),{cut:1,rewind:1});
  assert.equal(SpectatorFrame({elapsed:5,since:1,health:50,reduced:1}).age,0);
});

test('A loss cannot respawn detached surfaces and retains only the watched hull past eight seconds',t=>{
  const saved=globalThis.matchMedia;
  globalThis.matchMedia=()=>({matches:false});
  t.after(()=>{if(saved)globalThis.matchMedia=saved;else delete globalThis.matchMedia;});
  const scene=new T.Group(),body=new T.Group(),session=new AbortController();
  body.position.set(0,50,0);
  const parts=['wing','tail'].map(name=>{
    const section=new T.Group();
    section.name=name;
    body.add(section);
    return {nodes:[name],origin:[0,0,0]};
  });
  const values=new Float32Array(14);
  values[11]=1;
  const api={memory:{buffer:values.buffer},breakup_view:()=>0};
  const effect=breakup(scene,api,parts,session.signal);
  const arena={elapsed:0,pilots:[{health:0,components:[0,100]},{health:80}],events:[]};
  const event={time:0,velocity:[0,0,0],plane:0};
  arena.events.push({...event,id:1,kind:'detach',part:0},{...event,id:2,kind:'burst'},
    {...event,id:3,kind:'out'});
  const data={arena,bodies:[body],fleet:[{poses:[0,0,50],height:50}],focus:0};
  effect.update(data);
  effect.update(data);
  assert.equal(scene.children.length,3);
  assert.equal(scene.children.filter(m=>m.getObjectByName('wing')).length,1);
  arena.elapsed=8;
  effect.update(data);
  assert.equal(scene.children.length,3);
  arena.elapsed=8.01;
  effect.update(data);
  assert.deepEqual(scene.children.map(o=>o.name),['Retired body']);
  effect.update({...data,focus:1});
  assert.equal(scene.children.length,0);
  arena.elapsed=0;
  effect.update(data,null,1);
  assert.equal(scene.children.length,3);
  session.abort();
  assert.equal(scene.children.length,0);
});
