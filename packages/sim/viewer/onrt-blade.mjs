// Project recorded vertex colors onto the repaired W2025 port surface once per recording.
import {Box3, Triangle, Vector3} from './vendor/three.module.mjs';

export async function loadPortSurface(){
  const response=await fetch(new URL('./assets/onrt/port-surface.bin.gz',import.meta.url));
  if(!response.ok)throw Error('Could not load the port propeller surface');
  const buffer=await new Response(response.body.pipeThrough(new DecompressionStream('gzip'))).arrayBuffer();
  const [count,indexCount]=new Uint32Array(buffer,0,2);
  return {points:new Float32Array(buffer,12,3*count),index:new Uint32Array(buffer,12+12*count,indexCount)};
}

// Both exports are closed surfaces. Account for opposite solid and fluid boundary winding.
function surface(points,index){
  const vertices=Array.from({length:points.length/3},(_,i)=>new Vector3().fromArray(points,3*i));
  const normals=vertices.map(()=>new Vector3());
  let volume6=0;
  const faces=[];
  for(let start=0;start<index.length;start+=3){
    const [a,b,c]=[index[start],index[start+1],index[start+2]];
    const triangle=new Triangle(vertices[a],vertices[b],vertices[c]);
    const normal=triangle.getNormal(new Vector3());
    const twiceArea=2*triangle.getArea();
    if(twiceArea===0)continue;
    for(const i of [a,b,c])normals[i].addScaledVector(normal,twiceArea);
    volume6+=twiceArea*normal.dot(vertices[a]);
    faces.push({start,triangle,normal,center:triangle.getMidpoint(new Vector3())});
  }
  const winding=Math.sign(volume6);
  for(const face of faces)face.normal.multiplyScalar(winding);
  for(const normal of normals)normal.normalize().multiplyScalar(winding);
  return {faces,vertices,normals};
}

function partition(faces){
  const bounds=new Box3();
  for(const {triangle} of faces){
    bounds.expandByPoint(triangle.a);bounds.expandByPoint(triangle.b);bounds.expandByPoint(triangle.c);
  }
  if(faces.length<=12)return {bounds,faces};
  const size=bounds.getSize(new Vector3());
  const axis=size.x>=size.y&&size.x>=size.z?'x':size.y>=size.z?'y':'z';
  faces.sort((a,b)=>a.center[axis]-b.center[axis]);
  const middle=Math.floor(faces.length/2);
  return {bounds,left:partition(faces.slice(0,middle)),right:partition(faces.slice(middle))};
}

export function fitPortSurface(cad,wallPoints,wallIndex,diameter,turns){
  const points=new Float32Array(cad.points.length);
  const axis=new Vector3(1,0,0),point=new Vector3(),angle=-2*Math.PI*(turns%1);
  for(let i=0;i<points.length;i+=3)
    point.fromArray(cad.points,i).divideScalar(diameter).applyAxisAngle(axis,angle).toArray(points,i);
  const tree=partition(surface(wallPoints,wallIndex).faces);
  const target=surface(points,cad.index);
  const indices=new Uint32Array(points.length),weights=new Float32Array(points.length);
  const hit=new Vector3(),nearest=new Vector3(),barycentric=new Vector3();
  for(const [i,vertex] of target.vertices.entries()){
    let distance=Infinity,face;
    function visit(node,matchSide){
      if(node.bounds.distanceToPoint(vertex)>distance)return;
      if(node.faces){
        for(const candidate of node.faces){
          if(matchSide&&candidate.normal.dot(target.normals[i])<=0)continue;
          candidate.triangle.closestPointToPoint(vertex,hit);
          const d=hit.distanceTo(vertex);
          if(d<distance){distance=d;face=candidate;nearest.copy(hit);}
        }
      }else{
        const {left,right}=node;
        if(left.bounds.distanceToPoint(vertex)<right.bounds.distanceToPoint(vertex)){
          visit(left,matchSide);visit(right,matchSide);
        }else{visit(right,matchSide);visit(left,matchSide);}
      }
    }
    visit(tree,true);
    if(!face)visit(tree,false);
    indices.set(wallIndex.subarray(face.start,face.start+3),3*i);
    face.triangle.getBarycoord(nearest,barycentric).toArray(weights,3*i);
  }
  return {points,index:cad.index,indices,weights};
}
