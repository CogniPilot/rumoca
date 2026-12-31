// SPDX-License-Identifier: Apache-2.0
// Attach the Modelica rig after the Ocean baker has merged the materials.
import {Asset} from '../authoring/Entities/Actor/gltf-source.mjs';
import {DiscSkin, GreatWhite, Humpback, Joint, MantaRay, SpineSkin} from '../authoring/generated/swimmers.mjs';

function skinFor(rig) {
  if (rig === MantaRay) return ([,,z])=>DiscSkin({z});
  const [[front],[rear],[tail]]=rig.centers;
  const [s1,s2,s3]=rig.spreads;
  const {hasSnout}=rig;
  return ([x,y,z])=>SpineSkin({x,y,z,front,rear,tail,s1,s2,s3,hasSnout});
}

export function attachRig(asset,rig,skinForMesh) {
  const {doc,nodes}=asset;
  if (doc.skins?.length) throw Error('Expected the static Ocean bake');
  const joints=[nodes.push({name:'Root'})-1], origins=[[0,0,0]];
  const inverses=[[1,0,0,0, 0,1,0,0, 0,0,1,0, 0,0,0,1]];
  doc.scenes[doc.scene??0].nodes.push(joints[0]);
  for (const [i,name] of rig.bones.entries()) {
    const parent=rig.parents[i], [x,y,z]=rig.centers[i], [px,py,pz]=origins[parent];
    const {dx,dy,dz,ix,iy,iz}=Joint({x,y,z,px,py,pz});
    const rumocaHinge={axis:rig.axes[i],signal:rig.signals[i],angle:1};
    const index=nodes.push({name,translation:[dx,dy,dz],extras:{rumocaHinge}})-1;
    (nodes[joints[parent]].children??=[]).push(index);
    joints.push(index);
    origins.push(rig.centers[i]);
    inverses.push([1,0,0,0, 0,1,0,0, 0,0,1,0, ix,iy,iz,1]);
  }
  doc.skins=[{joints,skeleton:joints[0],inverseBindMatrices:asset.add(inverses,'MAT4')}];
  for (const node of nodes) if (node.mesh!=null) {
    for (const primitive of doc.meshes[node.mesh].primitives) {
      const {attributes}=primitive;
      const skin=asset.array(attributes.POSITION).map(skinForMesh(primitive));
      attributes.JOINTS_0=asset.add(skin.map(({parent,child,fin})=>[parent,child,fin,0]),'VEC4',5123);
      attributes.WEIGHTS_0=asset.add(skin.map(({baseWeight,jointWeight,finWeight})=>[baseWeight,jointWeight,finWeight,0]),'VEC4');
    }
    node.skin=0;
  }
}

export function skinSwimmer(path,animal) {
  const rig={whale:Humpback,shark:GreatWhite,manta:MantaRay}[animal];
  if (!rig) return;
  const asset=new Asset(path);
  const weights=skinFor(rig);
  attachRig(asset,rig,()=>weights);
  asset.save(path);
}
