import {loadInstance} from '../fmi3/instance.mjs';
import {sailRibbonEdge,sailRibbonHinge} from '../generated/scene-projections.mjs';

const {hinges,faces,frameStride,stateStride}=sailRibbonHinge(0);
const nodes=Array.from({length:hinges},(_,i)=>sailRibbonHinge(i));
let physics,loading;

export function sailTelltales(T){
  loading??=loadInstance('HobieTelltales',{}).then(model=>{physics=model;})
    .catch(error=>console.warn('Hobie telltales unavailable',error));
  const frame=new Float64Array(faces*frameStride),state=new Float64Array(faces*stateStride);
  const strips=[];
  let stamp;

  function add(parent,index,port,name){
    const geometry=new T.BufferGeometry();
    const coords=new T.BufferAttribute(new Float32Array(hinges*6),3).setUsage(T.DynamicDrawUsage);
    const indices=[];
    for(let i=0;i+1<hinges;i++){const j=2*i;indices.push(j,j+1,j+2,j+1,j+3,j+2);}
    geometry.setIndex(indices);geometry.setAttribute('position',coords);
    const mesh=new T.Mesh(geometry,new T.MeshStandardMaterial({color:port?0xc83e44:0x5bb873,roughness:.88,side:T.DoubleSide}));
    mesh.name=name;mesh.frustumCulled=false;mesh.visible=false;parent.add(mesh);
    const face=new T.Vector3();
    const frameOffset=index*frameStride,stateOffset=index*stateStride;
    const positions=state.subarray(stateOffset,stateOffset+3*hinges);
    let sampled=false;
    function sample(anchor,normal,gravity,pressure){
      sampled=true;
      face.copy(normal).multiplyScalar(port?1:-1);
      anchor.toArray(frame,frameOffset);
      face.toArray(frame,frameOffset+3);
      gravity.toArray(frame,frameOffset+6);
      pressure.toArray(frame,frameOffset+9);
    }
    function paint(){
      if(!sampled)return;
      mesh.visible=true;
      for(let i=0;i<hinges;i++){
        const {point:p,prior:a,following:b,halfWidth}=nodes[i];
        const edge=sailRibbonEdge(positions[p],positions[p+1],positions[p+2],
          positions[a],positions[a+1],positions[a+2],positions[b],positions[b+1],positions[b+2],
          face.x,face.y,face.z,halfWidth);
        coords.setXYZ(2*i,edge.x0,edge.y0,edge.z0);
        coords.setXYZ(2*i+1,edge.x1,edge.y1,edge.z1);
      }
      coords.needsUpdate=true;geometry.computeVertexNormals();
    }
    strips.push({mesh,paint});
    return {sample,mesh,positions,port};
  }
  function draw(time,visible){
    if(!visible||!physics){
      for(const {mesh} of strips)mesh.visible=false;
      stamp=undefined;
      return;
    }
    physics.set('frame',frame);
    physics.set('prior',state);
    physics.set('clock',time);
    physics.set('elapsed',stamp===undefined?-1:time-stamp);
    physics.get('ribbon',state);
    stamp=time;
    for(const {paint} of strips)paint();
  }
  return {add,draw};
}
