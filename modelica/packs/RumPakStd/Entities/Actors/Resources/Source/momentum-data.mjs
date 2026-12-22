// Read the typed, little-endian NPY arrays supplied in the MHR v1.2.2 release.
import {execFileSync} from 'node:child_process';
import {Quaternion,Vector3} from '../../../../../../../packages/sim/viewer/vendor/three.module.mjs';

export function array(archive,name,type,columns) {
  const bytes=execFileSync('unzip',['-p',archive,name+'.npy'],{maxBuffer:8*1024*1024});
  const start=10+bytes.readUInt16LE(8);
  const header=bytes.toString('ascii',10,start);
  if (bytes.toString('ascii',1,6)!=='NUMPY' || bytes[6]!==1 || !header.includes("'fortran_order': False"))
    throw Error('Unsupported NPY layout in '+name);
  const dtype={Float32Array:'<f4',Int32Array:'<i4',Uint32Array:'<U20'}[type.name];
  if (!header.includes("'descr': '"+dtype+"'")) throw Error('Unexpected element type in '+name);
  const values=new type(bytes.buffer.slice(bytes.byteOffset+start,bytes.byteOffset+bytes.length));
  if(!columns) return values;
  if(values.length%columns) throw Error('Incomplete row in '+name);
  return Array.from({length:values.length/columns},(_,i)=>Array.from(values.subarray(i*columns,(i+1)*columns)));
}

export function readRig(file) {
  const names=array(file,'joint_names',Uint32Array,20).map(chars=>String.fromCodePoint(...chars.filter(Boolean)));
  const parents=array(file,'joint_parents',Int32Array);
  const positions=array(file,'inverse_bind_pose',Float32Array,8).map(row=>
    new Vector3(...row.slice(0,3)).multiplyScalar(-.01/row[7]).applyQuaternion(new Quaternion(...row.slice(3,7)).invert()));
  return {names,parents,positions,byName:new Map(names.map((name,i)=>[name,i]))};
}

export function attachRig(asset,rig) {
  const {names,positions,parents}=rig;
  names.forEach((name,i)=>{
    const parent=parents[i];
    const offset=positions[i].clone();
    if(parent>=0)offset.sub(positions[parent]);
    asset.nodes.push({name,translation:offset.toArray(),children:[]});
  });
  parents.forEach((parent,i)=>{
    if(parent>=0)asset.nodes[parent].children.push(i);
    else asset.doc.scenes[0].nodes.push(i);
  });
  const inverse=positions.map(({x,y,z})=>[1,0,0,0,0,1,0,0,0,0,1,0,-x,-y,-z,1]);
  asset.doc.skins.push({joints:names.map((_,i)=>i),inverseBindMatrices:asset.add(inverse,'MAT4')});
}
