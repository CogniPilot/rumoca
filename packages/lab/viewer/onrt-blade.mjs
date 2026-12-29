// Project recorded vertex colors onto the repaired W2025 port surface once per recording.
import {Box3, Quaternion, Triangle, Vector3} from './vendor/three.module.mjs';
import {BladePanel, BladePose, BladeSide, BladeSplit} from './gui-charts.mjs';

export async function loadPortSurface(){
  const response=await fetch(new URL('./assets/onrt/port-surface.bin.gz',import.meta.url));
  if(!response.ok)throw Error('Could not load the port propeller surface');
  const buffer=await new Response(response.body.pipeThrough(new DecompressionStream('gzip'))).arrayBuffer();
  const [count,indexCount]=new Uint32Array(buffer,0,2);
  return {points:new Float32Array(buffer,12,3*count),index:new Uint32Array(buffer,12+12*count,indexCount)};
}

// Both exports are closed surfaces. Account for opposite solid and fluid boundary winding.
function surface(points,index,collectNormals){
  const vertices=Array.from({length:points.length/3},(_,i)=>new Vector3().fromArray(points,3*i));
  const normals=collectNormals?vertices.map(()=>new Vector3()):null;
  let volume6=0;
  const faces=[];
  for(let start=0;start<index.length;start+=3){
    const [a,b,c]=[index[start],index[start+1],index[start+2]];
    const triangle=new Triangle(vertices[a],vertices[b],vertices[c]);
    const normal=triangle.getNormal(new Vector3());
    const panel=BladePanel({area:triangle.getArea(),offset:normal.dot(vertices[a]),prior:volume6});
    if(!panel.weight)continue;
    volume6=panel.volume6;
    if(normals)for(const i of [a,b,c])normals[i].addScaledVector(normal,panel.weight);
    else faces.push({start,triangle,normal,center:triangle.getMidpoint(new Vector3())});
  }
  if(normals)for(const normal of normals)normal.normalize();
  return {faces,vertices,normals,volume6};
}

function partition(faces){
  const bounds=new Box3();
  for(const {triangle} of faces){
    bounds.expandByPoint(triangle.a);bounds.expandByPoint(triangle.b);bounds.expandByPoint(triangle.c);
  }
  const {x:width,y:height,z:depth}=bounds.getSize(new Vector3());
  const {axis,middle}=BladeSplit({width,height,depth,count:faces.length});
  if(!middle)return {bounds,faces};
  faces.sort((a,b)=>a.center.getComponent(axis)-b.center.getComponent(axis));
  return {bounds,left:partition(faces.slice(0,middle)),right:partition(faces.slice(middle))};
}

export function fitPortSurface(cad,wallPoints,wallIndex,diameter,turns){
  const points=new Float32Array(cad.points.length);
  const {scale,qx,qw}=BladePose({diameter,turns});
  const rotation=new Quaternion(qx,0,0,qw),point=new Vector3();
  for(let i=0;i<points.length;i+=3)
    point.fromArray(cad.points,i).multiplyScalar(scale).applyQuaternion(rotation).toArray(points,i);
  const {faces,volume6:wallVolume6}=surface(wallPoints,wallIndex,false);
  const tree=partition(faces);
  const {vertices,normals,volume6:bladeVolume6}=surface(points,cad.index,true);
  const indices=new Uint32Array(points.length),weights=new Float32Array(points.length);
  const hit=new Vector3(),nearest=new Vector3(),barycentric=new Vector3();
  for(const [i,vertex] of vertices.entries()){
    let distance=Infinity,face;
    function visit(node,matchSide){
      if(node.bounds.distanceToPoint(vertex)>distance)return;
      if(node.faces){
        for(const candidate of node.faces){
          if(matchSide&&!BladeSide({wallVolume6,bladeVolume6,alignment:candidate.normal.dot(normals[i])}).sameSide)continue;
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
