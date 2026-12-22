import {Quaternion,Vector3} from '../../../../../../packages/sim/viewer/vendor/three.module.mjs';

function retarget(source,actor,name) {
  const clip=source.doc.animations.find(a=>a.name===name);
  const clocks=new Map();
  return clip.channels.flatMap(channel=>{
    const {node:i,path}=channel.target,bone=source.nodes[i].name;
    if (path!=='rotation' && !(path==='translation' && bone==='pelvis')) return [];
    const j=actor.byName.get(bone);
    const {input,output}=clip.samplers[channel.sampler];
    if (!clocks.has(input)) clocks.set(input,actor.copyAttribute(source,input));
    const values=source.array(output);
    if (path==='rotation') {
      const left=actor.rotation(actor.parents.get(j)).invert().multiply(source.rotation(source.parents.get(i)));
      const right=source.rotation(i).invert().multiply(actor.rotation(j));
      for (const row of values) new Quaternion(...row).premultiply(left).multiply(right).normalize().toArray(row);
    } else {
      const a=source.nodes[i].translation,b=actor.nodes[j].translation;
      for (const row of values) row.forEach((v,k)=>{row[k]=b[k]+(v-a[k])*b[2]/a[2];});
    }
    return [{node:j,path,input:clocks.get(input),values}];
  });
}
function clip(actor,name,tracks) {
  const channels=[],samplers=[];
  for (const {node,path,input,values} of tracks) {
    channels.push({target:{node,path},sampler:samplers.length});
    samplers.push({input,output:actor.add(values,path==='rotation'?'VEC4':'VEC3'),interpolation:'LINEAR'});
  }
  (actor.doc.animations??=[]).push({name,channels,samplers});
}
const tilt=degrees=>new Quaternion().setFromAxisAngle(new Vector3(1,0,0),degrees*Math.PI/180);
function riderPose(actor,idle,hike) {
  const posed=new Map();
  const input=actor.add([[0]],'SCALAR');
  for (const side of ['l','r']) for (const [bone,angle] of [['thigh',-84],['calf',-8-57*hike],['foot',-8-38*hike]]) {
    const i=actor.byName.get(bone+'_'+side);
    posed.set(i,tilt(angle).multiply(actor.rotation(i)));
  }
  return idle.map(({node,path,values})=>{
    const parent=actor.parents.get(node);
    let value=values[0];
    if (path==='translation') value=[0,0,.12];
    else if (posed.has(node)) value=(posed.get(parent)?.clone()??actor.rotation(parent)).invert().multiply(posed.get(node)).toArray();
    else if (actor.nodes[node].name==='pelvis') value=actor.nodes[node].rotation;
    else if (actor.nodes[node].name==='spine_01') {
      const basis=actor.rotation(parent);
      value=basis.clone().invert().multiply(tilt(-8-44*hike)).multiply(basis).multiply(new Quaternion(...value)).toArray();
    }
    return {node,path,input,values:[value]};
  });
}
export function animate(actor,idles,walks) {
  const idle=retarget(idles,actor,'Idle_FoldArms_Loop');
  clip(actor,'Idle_FoldArms_Loop',idle);
  clip(actor,'Walk',retarget(walks,actor,'Walk_Loop'));
  clip(actor,'Sit',riderPose(actor,idle,0));
  clip(actor,'Hike',riderPose(actor,idle,1));
}
