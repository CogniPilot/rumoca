// SPDX-License-Identifier: Apache-2.0
import {Vector3} from './viewer/vendor/three.module.mjs';

// Group corners only across adjacent, smoothly joined triangles. The corner
// angles weight the normals independently of how a surface was triangulated.
export function creaseNormals(positions, indices, angle) {
  const count=indices.length;
  const parent=Uint32Array.from({length:count},(_,i)=>i);
  const face=new Float32Array(count);
  const edges=new Map(), limit=Math.cos(angle), stride=positions.length/3;
  const next=i=>i%3===2?i-2:i+1;
  const vec=(v,i)=>v.fromArray(positions,indices[i]*3);
  const a=new Vector3(), b=new Vector3(), c=new Vector3(), n=new Vector3();
  function root(i) {
    while(parent[i]!==i) {
      parent[i]=parent[parent[i]];
      i=parent[i];
    }
    return i;
  }
  for(let i=0;i<count;i+=3) {
    vec(a,i);
    n.crossVectors(vec(b,i+1).sub(a),vec(c,i+2).sub(a)).normalize().toArray(face,i);
    for(let j=i;j<i+3;j++) {
      const from=indices[j], to=indices[next(j)];
      const other=edges.get(to*stride+from);
      if(other===undefined) {
        edges.set(from*stride+to,j);
        continue;
      }
      edges.delete(to*stride+from);
      if(n.dot(b.fromArray(face,other-other%3))>=limit) {
        parent[root(j)]=root(next(other));
        parent[root(next(j))]=root(other);
      }
    }
  }
  const sum=new Float64Array(count*3);
  for(let i=0;i<count;i++) {
    const k=root(i)*3;
    vec(a,i);
    const radians=vec(b,next(i)).sub(a).angleTo(vec(c,next(next(i))).sub(a));
    n.fromArray(face,i-i%3).multiplyScalar(radians);
    sum[k]+=n.x;
    sum[k+1]+=n.y;
    sum[k+2]+=n.z;
  }
  const output=[], normals=[], remap=new Int32Array(count).fill(-1);
  const corners=new Uint32Array(count);
  for(let i=0;i<count;i++) {
    const k=root(i);
    if(remap[k]<0) {
      remap[k]=output.length;
      output.push(indices[i]);
      n.fromArray(sum,k*3).normalize().toArray(normals,normals.length);
    }
    corners[i]=remap[k];
  }
  return {vertices:output, normals, indices:corners};
}
