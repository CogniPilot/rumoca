import {Group} from './vendor/three.module.mjs';
import {poseToScene} from './frames.mjs';
import {fitSurfaces} from './surface-fitting.mjs';

const joints=['root','c_spine2',...['l','r'].flatMap(side=>
  ['upleg','lowleg','foot','uparm','lowarm','wrist'].map(part=>side+'_'+part))];
const shirtColors=[0x578c91,0xcba264,0xab6074,0x768caa,0x899268];
const hairColors=[0x292525,0x51392e,0x845739,0x9d5240,0xcfb580,0xc9c7bd];

export async function momentumVisual(gltf,profile,{includeWardrobe=false}={}){
  const {look}=profile;
  const root=new Group(),skin=gltf.scene,meshes=[];
  root.userData.stature=profile.height;
  root.add(skin);
  const hair=[look[0]===2?'ponytail01':'short02',null,'bob01','ponytail01','short04','afro01','long01'][look[3]-1];
  skin.traverse(mesh=>{
    if(!mesh.isSkinnedMesh)return;
    const mat=mesh.material,name=mat.name;
    if(name.startsWith('hair_')){
      mesh.visible=name==='hair_'+hair;
      mat.color.setHex(hairColors[look[9]-1]);
    }
    if(name==='Eyebrows')mesh.visible=look[7]!==3;
    if(name==='Skin')mat.color.setHex([0xffefdf,0xc88b68,0x825740][look[10]-1]);
    if(name==='Iris')mat.color.setHex([0x816243,0xa2885c,0x789bb2,0x8ea580][look[11]-1]);
    if(name==='clothing_tshirt' || name==='clothing_hoodie'){
      mesh.visible=name===(look[1]===1?'clothing_tshirt':'clothing_hoodie');
      mat.color.setHex(shirtColors[look[2]-1]);
    }
    if(mesh.visible || includeWardrobe) {
      meshes.push(mesh);
      mesh.castShadow=true;
      mesh.frustumCulled=false;
    }
  });
  const basis=await gltf.parser.getDependency('bufferView',skin.userData.shapeDirectionsView);
  await fitSurfaces(meshes,profile,new Float32Array(basis));
  const body=meshes.find(m=>m.material.name==='Skin').geometry.boundingBox;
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
