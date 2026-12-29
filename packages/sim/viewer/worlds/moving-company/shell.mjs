// SPDX-License-Identifier: Apache-2.0
import * as T from '../../vendor/three.module.mjs';
import {rounded} from './surfaces.mjs';

function outline(size,dimensions,segments) {
  const [w,,h]=size;
  const [width,height,below]=dimensions;
  const radius=height/2;
  const points=[];
  for(const sign of [1,-1]){
    for(let i=0;i<=segments;i++){
      const a=Math.PI*(i/segments-.5);
      points.push(new T.Vector2(sign*(width/2-radius+radius*Math.cos(a))/w,
        .5+(sign*radius*Math.sin(a)-below)/h));
    }
  }
  return points;
}

// Replace the two central end quads with annuli. A second, inward-facing
// shell meets the outer shell at the perimeter of each punched opening.
export function shell(size,dimensions,detail) {
  const [w,d,h]=size;
  const thickness=dimensions?.[3];
  const r=detail?.008:0;
  const source=detail?rounded(1,1,1,r,null).geometry:new T.BoxGeometry();
  const {position,normal,uv}=source.attributes;
  const vertices=[...position.array],normals=[...normal.array],tex=[...uv.array];
  const panels=Array(position.count).fill(0),triangles=[];
  // A sealed payload has no cutouts or interior walls.
  if(!dimensions){
    for(const [face,group] of source.groups.entries()){
      for(let k=group.start;k<group.start+group.count;k++){
        panels[source.index.getX(k)]=[0,0,2,2,1,1][face];
      }
    }
    source.setAttribute('panelIndex',new T.Float32BufferAttribute(panels,1));
    source.clearGroups();
    return source;
  }
  for (const [i,group] of source.groups.entries()){
    const center=group.start+(group.count-6)/2;
    for(let k=group.start;k<group.start+group.count;k++){
      if(i>=4 && k>=center && k<center+6)continue;
      const index=source.index.getX(k);
      panels[index]=[0,0,2,2,1,1][i];
      triangles.push(index);
    }
  }
  source.dispose();
  function vertex(x,y,z,nx,ny,nz,u,v,panel) {
    vertices.push(x,y,z);
    normals.push(nx,ny,nz);
    tex.push(u,v);
    panels.push(panel);
    return panels.length-1;
  }
  const hole=outline(size,dimensions,detail?24:5);
  function face(sign,inward) {
    const a=.5-(inward?thickness/w:r),b=.5-(inward?thickness/h:r);
    const z=sign*(.5-(inward?thickness/d:0));
    const border=[[-a,-b],[a,-b],[a,b],[-a,b]].map(p=>new T.Vector2(...p));
    const indices=T.ShapeUtils.triangulateShape(border,[hole]);
    const offset=panels.length,nz=inward?-sign:sign;
    for(const {x,y} of [...border,...hole])vertex(x,y,z,0,0,nz,.5+sign*x,.5+y,inward?3:1);
    for(const [i,j,k] of indices)
      triangles.push(offset+i,offset+(nz>0?j:k),offset+(nz>0?k:j));
  }
  function lip(sign) {
    for(const [i,a] of hole.entries()){
      const b=hole[(i+1)%hole.length];
      const n=new T.Vector2(a.y-b.y,b.x-a.x).normalize();
      const strip=(p,t)=>vertex(p.x,p.y,sign*(.5-t*thickness/d),n.x,n.y,0,p.x,t,4);
      const p=strip(a,0),q=strip(b,0),u=strip(a,1),v=strip(b,1);
      if(sign>0)triangles.push(p,q,u,q,v,u);
      else triangles.push(p,u,q,q,u,v);
    }
  }
  const interior=new T.BoxGeometry(1-2*thickness/w,1-2*thickness/h,1-2*thickness/d);
  for(let i=0;i<24;i+=3){
    for(const k of [i,i+2,i+1]){
      const index=interior.index.getX(k);
      const v=new T.Vector3().fromBufferAttribute(interior.attributes.position,index);
      const n=new T.Vector3().fromBufferAttribute(interior.attributes.normal,index).negate();
      triangles.push(vertex(v.x,v.y,v.z,n.x,n.y,n.z,v.x,v.z,3));
    }
  }
  interior.dispose();
  for(const sign of [-1,1]){
    face(sign,false);
    face(sign,true);
    lip(sign);
  }
  const geo=new T.BufferGeometry();
  geo.setAttribute('position',new T.Float32BufferAttribute(vertices,3));
  geo.setAttribute('normal',new T.Float32BufferAttribute(normals,3));
  geo.setAttribute('uv',new T.Float32BufferAttribute(tex,2));
  geo.setAttribute('panelIndex',new T.Float32BufferAttribute(panels,1));
  geo.setIndex(triangles);
  return geo;
}
