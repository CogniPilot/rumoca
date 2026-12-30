import {Group} from './vendor/three.module.mjs';
import {wardrobe} from './gui-launcher.mjs';
import {poseToScene} from './frames.mjs';
import {fitSurfaces} from './surface-fitting.mjs';

const joints=['root','c_spine2',...['l','r'].flatMap(side=>
  ['upleg','lowleg','foot','uparm','lowarm','wrist'].map(part=>side+'_'+part))];

export function wardrobeMeshes(skin,look,includeWardrobe=false){
  const meshes=[];
  const hair=wardrobe.hairChoices[look[3]-1]||wardrobe.defaultHair[look[0]-1];
  const skinSlot=wardrobe.skinChoices[look[10]-1];
  skin.traverse(mesh=>{
    if(!mesh.isSkinnedMesh)return;
    const mat=mesh.material,name=mat.name;
    if(name&&wardrobe.hairMeshes.includes(name)){
      mesh.visible=name===wardrobe.hairMeshes[hair-1];
      mat.color.setHex(wardrobe.hairColors[look[9]-1]);
    }
    if(name===wardrobe.browMaterial)mesh.visible=look[7]!==wardrobe.hiddenBrows;
    if(name===wardrobe.skinMaterial)mat.color.setHex(wardrobe.skinColors[skinSlot-1]);
    if(name===wardrobe.eyeMaterial)mat.color.setHex(wardrobe.eyeColors[look[11]-1]);
    if(wardrobe.shirts.includes(name)){
      mesh.visible=name===wardrobe.shirts[look[1]-1];
      mat.color.setHex(wardrobe.shirtColors[look[2]-1]);
    }
    if(mesh.visible || includeWardrobe) {
      meshes.push(mesh);
      mesh.castShadow=true;
      mesh.frustumCulled=false;
    }
  });
  return meshes;
}

export async function momentumVisual(gltf,profile,{includeWardrobe=false}={}){
  const root=new Group(),skin=gltf.scene;
  root.userData.stature=profile.height;
  root.add(skin);
  const meshes=wardrobeMeshes(skin,profile.look,includeWardrobe);
  const basis=await gltf.parser.getDependency('bufferView',skin.userData.shapeDirectionsView);
  await fitSurfaces(meshes,profile,new Float32Array(basis));
  const body=meshes.find(m=>m.material.name===wardrobe.skinMaterial).geometry.boundingBox;
  skin.scale.setScalar(profile.height/(body.max.y-body.min.y));
  skin.position.y=-body.min.y*skin.scale.y;
  skin.rotation.y=Math.PI/2;
  const bones=joints.map(name=>skin.getObjectByName(name));
  function update(pose,animation,seconds,angles){
    poseToScene(pose,root);
    bones.forEach((bone,i)=>bone.rotation.set(angles[i*2],0,angles[i*2+1],'ZXY'));
  }
  return {root,update};
}
