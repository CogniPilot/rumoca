export const rigCapsuleValues=28*7;
export const rigVertexValues=64*3;
const rigRateValues=3;
export const rigContactValues=rigCapsuleValues+rigVertexValues+rigRateValues;
const fields=['rigContactCapsules','rigContactVertices','rigContactRates'];
export const geometryScale=1600;
const rateScale=800,radiusScale=131068;
const fieldScale=index=>index<rigCapsuleValues&&index%7===6?radiusScale:
  index<rigCapsuleValues+rigVertexValues?geometryScale:rateScale;
export const packedSailContactBytes=4+2*rigContactValues;

// The validated rig's local coordinates fit in millimetre-scale signed
// integers. Active capsule radii stay positive when quantized.
export function packSailContact(stamp,values){
  const bytes=new Uint8Array(packedSailContactBytes),view=new DataView(bytes.buffer);
  view.setFloat32(0,stamp,true);
  for(let i=0;i<rigContactValues;i++){
    const scale=fieldScale(i),value=Math.round(values[i]*scale);
    view.setInt16(4+2*i,scale===radiusScale&&values[i]>0?Math.max(1,value):value,true);
  }
  return bytes;
}

export function unpackSailContact(bytes){
  if(!(bytes instanceof Uint8Array)||bytes.byteLength!==packedSailContactBytes)return;
  const view=new DataView(bytes.buffer,bytes.byteOffset,bytes.byteLength);
  const stamp=view.getFloat32(0,true),values=new Float32Array(rigContactValues);
  for(let i=0;i<values.length;i++)values[i]=view.getInt16(4+2*i,true)/fieldScale(i);
  if(Number.isFinite(stamp)&&stamp>0&&validSailContact(values))return {stamp:stamp*1000,values};
}

export function sailCollisionRank(id){
  let hash=2166136261;
  for(const character of id)hash=Math.imul(hash^character.codePointAt(0),16777619);
  return (hash>>>0)/4294967296;
}

export function validSailContact(values){
  if(values?.length!==rigContactValues||!(values[6]>0))return false;
  for(let i=0;i<rigContactValues;i++){
    const value=values[i];
    if(!Number.isFinite(value)||Math.abs(value)>(i<rigCapsuleValues+rigVertexValues?20:40))return false;
    if(i<rigCapsuleValues&&i%7===6&&(value<0||value>.25))return false;
  }
  return true;
}

export function readSailContact(model,prefix=''){
  const names=fields.map(name=>prefix+name);
  if(!names.every(name=>model?.has(name)))return;
  const [capsules,vertices,rates]=model.getMany(names);
  const values=new Float32Array(rigContactValues);
  values.set(capsules);
  values.set(vertices,rigCapsuleValues);
  values.set(rates,rigCapsuleValues+rigVertexValues);
  if(validSailContact(values))return values;
}

export function sailContactSlots(count){
  const capsules=new Float64Array(count*rigCapsuleValues);
  const vertices=new Float64Array(count*rigVertexValues);
  const rates=new Float64Array(count*rigRateValues);
  return {
    clear(){capsules.fill(0);vertices.fill(0);rates.fill(0);},
    set(slot,values){
      if(!values){
        capsules.fill(0,slot*rigCapsuleValues,(slot+1)*rigCapsuleValues);
        vertices.fill(0,slot*rigVertexValues,(slot+1)*rigVertexValues);
        rates.fill(0,slot*rigRateValues,(slot+1)*rigRateValues);
        return;
      }
      for(let i=0;i<rigCapsuleValues;i++)capsules[slot*rigCapsuleValues+i]=values[i];
      for(let i=0;i<rigVertexValues;i++)vertices[slot*rigVertexValues+i]=values[rigCapsuleValues+i];
      for(let i=0;i<rigRateValues;i++)rates[slot*rigRateValues+i]=values[rigCapsuleValues+rigVertexValues+i];
    },
    write(model,prefix){model.set(prefix+'RigCapsules',capsules);model.set(prefix+'RigVertices',vertices);model.set(prefix+'RigRates',rates);}
  };
}

export function drawSailContact(painter,group,values){
  if(!group?.visible||!values)return;
  painter.rigCapsules(group,values.subarray?values.subarray(0,rigCapsuleValues):values.slice(0,rigCapsuleValues));
  const lines=[];
  for(const [base,rows] of [[0,10],[40,6]]){
    for(let row=0;row<rows-1;row++)for(let column=0;column<3;column++){
      const start=base+row*4+column;
      for(const [a,b] of [[0,1],[1,5],[5,4],[4,0],[0,5]]){
        const i=rigCapsuleValues+3*(start+a),j=rigCapsuleValues+3*(start+b);
        lines.push(values[i],values[i+1],values[i+2],values[j],values[j+1],values[j+2]);
      }
    }
  }
  painter.lines(group,lines,'#9de0a0');
}
