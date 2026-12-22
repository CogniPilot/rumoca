import * as T from './vendor/three.module.mjs';
import {finishWhaler} from './marine-finishes.mjs';

const shells=new Map();
const pending=new Map();
export function loadVehicleShell(name){
  if(shells.has(name))return;
  if(!pending.has(name)){
    const request=import('./vendor/gltf-loader.mjs').then(async ({GLTFLoader})=>{
      const asset=new URL('./assets/'+name+'.glb',import.meta.url);
      asset.search=new URL(import.meta.url).search;
      const {scene}=await new GLTFLoader().loadAsync(asset.href);
      if(name==='boston-whaler-190')await finishWhaler(T,scene);
      scene.rotation.x=Math.PI/2;
      shells.set(name,scene);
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
