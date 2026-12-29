// The optional store models share their geometry and material across every
// pilot. A round with a tracer occupies one simulation slot and gets a trail.
import {sceneKit as T} from './frames.mjs';
import {linkToScene,enuToScene,poseToScene} from './frames.mjs';
import {glbForward} from './linked-visual.mjs';
import {modelAssetUrl} from './worlds.mjs';
import {FleetBatches,FleetMount} from './generated/flight.mjs';
import {matchEffects,pieceFlags} from './match-effects.mjs';
import {loadModel} from './library-model.mjs';
import {addSpawnedModel} from './model-spawn.mjs';

function batch(root,asset,name,capacity){
  const parts=[];
  asset.getObjectByName(name).traverse(child=>{
    if(!child.isMesh)return;
    const mesh=new T.InstancedMesh(child.geometry,child.material,capacity);
    mesh.name=name;
    mesh.count=0;
    mesh.instanceMatrix.setUsage(T.DynamicDrawUsage);
    root.add(mesh);
    parts.push(mesh);
  });
  return {
    reset(){for(const part of parts)part.count=0;},
    add(matrix){
      for(const part of parts)if(part.count<capacity)part.setMatrixAt(part.count++,matrix);
    },
    finish(){
      for(const part of parts){
        part.visible=!!part.count;
        if(!part.visible)continue;
        part.instanceMatrix.needsUpdate=true;
        part.computeBoundingSphere();
      }
    },
  };
}

export async function matchVisuals({body,entity,equipment},size,signal,surface){
  const url=modelAssetUrl(entity.id,equipment.matchAsset);
  const [{scene:asset},effects]=await Promise.all([
    loadModel(url,undefined,{signal}),matchEffects(body.parent,signal,equipment)
  ]);
  if(signal.aborted)return;
  const root=new T.Group();
  const parts={};
  for(const [name,capacity] of Object.entries(FleetBatches({aircraft:size}))){
    parts[name]=batch(root,asset,name,capacity);
  }
  const all=Object.values(parts);
  const pieces=pieceFlags.map(row=>row.map(visible=>
    Object.keys(visible).filter(name=>visible[name]).map(name=>parts[name])));
  root.name='Match equipment';
  surface?.apply(root);
  addSpawnedModel(body.parent,root);
  signal.addEventListener('abort',()=>{
    root.removeFromParent();
    const materials=new Set();
    root.traverse(mesh=>{
      if(!mesh.isMesh)return;
      mesh.dispose();
      mesh.geometry.dispose();
      materials.add(mesh.material);
    });
    for(const mat of materials)mat.dispose();
  },{once:true});
  const aircraft=new T.Object3D(),item=new T.Object3D();
  const normal=new T.Vector3(0,0,-1),axis=new T.Vector3();
  const axisCorrection=new T.Quaternion().setFromAxisAngle(new T.Vector3(0,1,0),glbForward);
  let stations;
  return {camera:effects.camera, update(data){
    const {mounts,arena,fleet}=data;
    if(mounts)stations=mounts;
    const sources=effects.update(data,stations);
    for(const group of all)group.reset();
    for(const [i,p] of arena.pilots.entries()){
      if(!sources[i].active)continue;
      linkToScene(fleet[i].poses,0,aircraft);
      item.quaternion.copy(aircraft.quaternion).multiply(axisCorrection);
      if(sources[i].cannon){
        const [forward,left,up]=stations[0];
        item.position.set(forward,up,-left).applyQuaternion(aircraft.quaternion).add(aircraft.position);
        item.updateMatrix();
        parts.Cannon.add(item.matrix);
      }
      const rack=fleet[i].carried;
      for(let row=0;rack && row+8<=rack.length;row+=8){
        const visible=FleetMount({entityId:rack[row],rack:p.rack,
          portHealth:p.components[0],starboardHealth:p.components[1]});
        if(!visible.AIM9X&&!visible.Pylon)continue;
        poseToScene({r:rack.subarray(row+1,row+4),q:rack.subarray(row+4,row+8)},item);
        item.quaternion.multiply(axisCorrection);
        item.updateMatrix();
        for(const name in visible)if(visible[name])parts[name].add(item.matrix);
      }
    }
    for(const p of arena.shots){
      enuToScene(...p.position,item.position);
      enuToScene(...p.direction,axis);
      item.quaternion.setFromUnitVectors(normal,axis);
      item.updateMatrix();
      for(const part of pieces[+!!p.missile][+!!p.tracer])part.add(item.matrix);
    }
    for(const group of all)group.finish();
  }};
}
