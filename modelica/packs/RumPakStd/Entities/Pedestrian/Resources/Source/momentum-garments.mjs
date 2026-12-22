// Register CC0 garment topology onto the MHR neutral rig once during asset import.
import {Quaternion,Vector3} from '../../../../../../../packages/sim/viewer/vendor/three.module.mjs';

const limbs={thigh:['upleg','calf','lowleg'],calf:['lowleg','foot','foot'],
  upperarm:['uparm','lowerarm','lowarm'],lowerarm:['lowarm','hand','wrist']};
const torso={Root:'body_world',pelvis:'root',spine_01:'c_spine0',spine_02:'c_spine1',
  spine_03:'c_spine2',neck_01:'c_neck',head:'c_head'};

function registration(source,node,rig) {
  const name=source.nodes[node].name;
  const side=name.slice(-1), stem=name.slice(0,-2);
  const limb=limbs[stem];
  const other={foot:'foot',ball:'ball',hand:'wrist',clavicle:'clavicle'};
  const mapped=limb?side+'_'+limb[0]:torso[name]??side+'_'+(other[stem]??'wrist');
  const joint=rig.byName.get(mapped);
  if(joint===undefined)throw Error('Missing MHR joint '+mapped);
  const from=source.origin(node),to=rig.positions[joint],rotation=new Quaternion();
  let scale=1.04;
  if(limb){
    const distal=source.origin(source.byName.get(limb[1]+'_'+side)).sub(from);
    const target=rig.positions[rig.byName.get(side+'_'+limb[2])].clone().sub(to);
    scale=target.length()/distal.length();
    rotation.setFromUnitVectors(distal.normalize(),target.normalize());
  }
  // Match the donor's 1.659 m crown and 1.55 m eye line to the MHR cranium.
  if(name==='head')return {joint,from:new Vector3(0,1.55,.055),to:new Vector3(0,1.619,.046),rotation,scale:1.04};
  return {joint,from,to,rotation,scale};
}

export function registerGarment(source,primitive,skin,rig) {
  const maps=source.doc.skins[skin].joints.map(j=>registration(source,j,rig));
  const rest=source.array(primitive.attributes.POSITION);
  const weights=source.array(primitive.attributes.WEIGHTS_0);
  const indices=source.array(primitive.attributes.JOINTS_0);
  const positions=rest.map((point,i)=>{
    const value=new Vector3();
    for(let k=0;k<4;k++){
      if(!weights[i][k])continue;
      const m=maps[indices[i][k]];
      value.addScaledVector(new Vector3(...point).sub(m.from).multiplyScalar(m.scale)
        .applyQuaternion(m.rotation).add(m.to),weights[i][k]);
    }
    return value.toArray();
  });
  return {positions,weights,joints:indices.map(row=>row.map(j=>maps[j].joint))};
}

export function copyMaterial(out,source,index,name) {
  const material=structuredClone(source.doc.materials[index]);
  material.name=name;
  const pbr=material.pbrMetallicRoughness;
  if(pbr?.baseColorTexture){
    const image=source.doc.images[source.doc.textures[pbr.baseColorTexture.index].source];
    const view=source.doc.bufferViews[image.bufferView],start=view.byteOffset??0;
    const img=out.doc.images.push({mimeType:image.mimeType,
      bufferView:out.view(source.source.subarray(start,start+view.byteLength))})-1;
    pbr.baseColorTexture={index:out.doc.textures.push({source:img})-1};
  }
  delete material.normalTexture;delete material.occlusionTexture;delete material.extensions;
  return out.doc.materials.push(material)-1;
}
