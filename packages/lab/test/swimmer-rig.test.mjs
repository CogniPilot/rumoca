// SPDX-License-Identifier: Apache-2.0
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import test from 'node:test';
import {bindHinges} from '../viewer/linked-visual.mjs';
import {GLTFLoader} from '../viewer/vendor/gltf-loader.mjs';
import {Texture,Vector3} from '../viewer/vendor/three.module.mjs';

async function swimmer(entity) {
  const root=new URL('../../../modelica/packs/RumPakStd/Entities/'+entity+'/',import.meta.url);
  const bytes=await readFile(new URL('Resources/Visualization/'+entity+'.glb',root));
  const loader=new GLTFLoader();
  loader.register(()=>({name:'testTextures',loadTexture:async()=>new Texture()}));
  const {scene}=await loader.parseAsync(Uint8Array.from(bytes).buffer,'');
  scene.updateMatrixWorld();
  return scene;
}

function extremity(scene,axis,sign) {
  let mesh,index,best=-Infinity;
  scene.traverse(node=>{
    if (!node.isSkinnedMesh) return;
    const xyz=node.geometry.getAttribute('position');
    for(let i=0;i<xyz.count;i++) {
      const distance=sign*xyz.getComponent(i,axis);
      if(distance>best) { best=distance; mesh=node; index=i; }
    }
  });
  assert.ok(mesh,'missing swimmer skin');
  return ()=>mesh.getVertexPosition(index,new Vector3());
}

for (const [entity,tailAxis,channels] of [
  ['Humpback','y',['front','rear','fluke','port','starboard']],
  ['GreatWhite','z',['trunkFlex','peduncle','caudal','finAngle','finAngle']],
]) {
  test(entity+' catalog skin follows each joint and returns to rest',async()=>{
    const scene=await swimmer(entity);
    const tail=extremity(scene,0,-1),port=extremity(scene,2,-1),starboard=extremity(scene,2,1);
    const sensors=new Map(),update=bindHinges(scene,name=>sensors.get(name)??0);
    const rest=[tail(),port(),starboard()];
    for (const [i,channel] of channels.entries()) {
      const tip=i<3 ? 0 : i-2, axis=i<3 ? tailAxis : 'y';
      sensors.set('system.'+channel,.25);
      update();
      scene.updateMatrixWorld();
      const moved=[tail(),port(),starboard()];
      assert.ok(Math.abs(moved[tip][axis]-rest[tip][axis])>.05,channel);
      if(i>=3) assert.ok(moved[0].distanceTo(rest[0])<1e-6,'fin rotated the tail');
      sensors.clear();
      update();
      scene.updateMatrixWorld();
      [tail(),port(),starboard()].forEach((v,j)=>assert.ok(v.distanceTo(rest[j])<1e-6));
    }
  });
}

for(const [entity,joints] of [['MantaRay',['Wing']],['HerringGull',['Shoulder','Wrist']]]) {
  test(entity+' bends either wing independently without displacing the opposite tip',async()=>{
    const scene=await swimmer(entity);
    const tips=[extremity(scene,2,-1),extremity(scene,2,1)];
    const rest=tips.map(read=>read());
    const angles=new Map(),update=bindHinges(scene,name=>angles.get(name)??0);
    for(const [i,side] of ['port','starboard'].entries()) for(const joint of joints) {
      angles.set('system.'+side+joint,.4);
      update();
      scene.updateMatrixWorld();
      assert(tips[i]().y-rest[i].y>.08,side+joint);
      assert(tips[1-i]().distanceTo(rest[1-i])<1e-6);
      angles.clear();
      update();
      scene.updateMatrixWorld();
      assert(tips[i]().distanceTo(rest[i])<1e-6);
    }
  });
}

test('gull retracts its toes and extends its neck in flight',async()=>{
  const scene=await swimmer('HerringGull');
  const bill=extremity(scene,0,1),foot=extremity(scene,1,-1),tail=extremity(scene,0,-1);
  const angles=new Map(),update=bindHinges(scene,name=>angles.get(name)??0);
  const lowered=foot(),flight=bill(),aft=tail();
  angles.set('system.neckLift',.75);
  angles.set('system.headPitch',-.43);
  update();
  scene.updateMatrixWorld();
  assert(bill().y>flight.y+.075);
  assert(foot().distanceTo(lowered)<1e-6);
  angles.clear();
  for(const side of ['port','starboard']) {
    angles.set('system.'+side+'Hip',1.18);
    angles.set('system.'+side+'Ankle',.55);
    angles.set('system.'+side+'Fold',.33);
  }
  angles.set('system.toeTuck',1.22);
  update();
  scene.updateMatrixWorld();
  assert(foot().x<lowered.x-.09);
  assert(foot().y>lowered.y+.045);
  assert(bill().distanceTo(flight)<1e-6);
  assert(tail().distanceTo(aft)<1e-6);
});
