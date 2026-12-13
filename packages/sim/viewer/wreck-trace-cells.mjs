// Trace stationary cell vectors through shared polygon faces in survey coordinates.
export function cellTracer({first,corner,points,owner,other,offset,incident,V,position}){
  function sub(a,b){return [a[0]-b[0],a[1]-b[1],a[2]-b[2]];}
  function cross(a,b){return [a[1]*b[2]-a[2]*b[1],a[2]*b[0]-a[0]*b[2],a[0]*b[1]-a[1]*b[0]];}
  function dot(a,b){return a[0]*b[0]+a[1]*b[1]+a[2]*b[2];}
  function triangleTime(pos,v,a,b,c){
    const edge=sub(b,a),side=sub(c,a),h=cross(v,side),det=dot(edge,h);
    if(Math.abs(det)<1e-15)return Infinity;
    const s=sub(pos,a),u=dot(s,h)/det;if(u < -1e-8||u>1+1e-8)return Infinity;
    const q=cross(s,edge),w=dot(v,q)/det;if(w < -1e-8||u+w>1+1e-8)return Infinity;
    const t=dot(side,q)/det;
    return t>1e-8?t:Infinity;
  }
  const faceCache=new Map();
  function faceGeometry(f){
    let geom=faceCache.get(f);
    if(!geom){
      const vertices=[],mid=[0,0,0],area=[0,0,0],n=first[f+1]-first[f];
      for(let j=first[f];j<first[f+1];j++){
        const p=points.subarray(3*corner[j],3*corner[j]+3);vertices.push(p);
        for(let d=0;d<3;d++)mid[d]+=p[d]/n;
      }
      for(let j=0;j<n;j++){const a=cross(sub(vertices[j],mid),sub(vertices[(j+1)%n],mid));for(let d=0;d<3;d++)area[d]+=a[d];}
      geom={mid,area,vertices};
      if(faceCache.size>=32768)faceCache.clear();
      faceCache.set(f,geom);
    }
    return geom;
  }
  return function trace(seed,direction){
    const path=[],pos=[...position(seed)];
    let c=seed,entry=-1;
    for(let step=0;step<420;step++){
      const v=[direction*V[3*c],direction*V[3*c+1],direction*V[3*c+2]];
      if(dot(v,v)<1e-10)break;
      path.push([pos[0],pos[1],pos[2],c]);
      let exit=-1,t=Infinity;
      for(let j=offset[c];j<offset[c+1];j++){
        const f=incident[j],{mid,area,vertices}=faceGeometry(f);
        const outward=dot(area,v)*(owner[f]===c?1:-1);
        if(f===entry){if(outward>0)return path;continue;}
        if(outward<=0)continue;
        for(let k=0;k<vertices.length;k++){
          const hit=triangleTime(pos,v,mid,vertices[k],vertices[(k+1)%vertices.length]);
          if(hit<t){exit=f;t=hit;}
        }
      }
      if(exit<0)break;
      for(let d=0;d<3;d++)pos[d]+=t*v[d];
      const dest=owner[exit]===c?other[exit]:owner[exit];
      if(dest<0||step===419){path.push([pos[0],pos[1],pos[2],c]);break;}
      c=dest;entry=exit;
    }
    return path;
  }
}
