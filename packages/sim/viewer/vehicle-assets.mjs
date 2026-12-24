import * as T from './vendor/three.module.mjs';
import {finishWhaler} from './marine-finishes.mjs';

const shells=new Map();
const pending=new Map();
const packShells = {
  hobie: {asset:'../library/models/Entities.Hobie16.Plant/hobie-rigged.glb', node:'HobieHulls'},
};
export function loadVehicleShell(name){
  if(shells.has(name))return;
  if(!pending.has(name)){
    const request=import('./vendor/gltf-loader.mjs').then(async ({GLTFLoader})=>{
      const source=packShells[name];
      const asset=new URL(source?.asset ?? './assets/'+name+'.glb',import.meta.url);
      asset.search=new URL(import.meta.url).search;
      const {scene}=await new GLTFLoader().loadAsync(asset.href);
      if(name==='boston-whaler-190')await finishWhaler(T,scene);
      let shell=scene;
      if(source?.node){
        const part=scene.getObjectByName(source.node);
        if(!part)throw Error('Vehicle GLB is missing '+source.node);
        scene.updateMatrixWorld(true);
        const subtree=part.clone(true);
        part.matrixWorld.decompose(subtree.position,subtree.quaternion,subtree.scale);
        shell=new T.Group();
        shell.add(subtree);
      }
      shell.rotation.x=Math.PI/2;
      shells.set(name,shell);
    }).finally(()=>pending.delete(name));
    pending.set(name,request);
  }
  return pending.get(name);
}
export function vehicleShell(name){
  const shell=shells.get(name).clone(true);
  shell.traverse(o=>{o.userData.sharedVehicleAsset=true;});
  return shell;
}
