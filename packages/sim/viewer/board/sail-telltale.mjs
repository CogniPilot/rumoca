import {loadInstance} from '../fmi3/instance.mjs';

const links=2,hinges=links+1,faceCount=12,frameStride=12,stateStride=2*hinges*3;
let physics,loading;

export function sailTelltales(T){
  loading??=loadInstance('HobieTelltales',{}).then(model=>{physics=model;})
    .catch(error=>console.warn('Hobie telltales unavailable',error));
  const frame=new Float64Array(faceCount*frameStride),state=new Float64Array(faceCount*stateStride);
  const strips=[];
  let stamp;

  function add(parent,index,port,name){
    const geometry=new T.BufferGeometry();
    const coords=new T.BufferAttribute(new Float32Array(hinges*6),3).setUsage(T.DynamicDrawUsage);
    const indices=[];
    for(let i=0;i<links;i++){const j=2*i;indices.push(j,j+1,j+2,j+1,j+3,j+2);}
    geometry.setIndex(indices);geometry.setAttribute('position',coords);
    const mesh=new T.Mesh(geometry,new T.MeshStandardMaterial({color:port?0xc83e44:0x5bb873,roughness:.88,side:T.DoubleSide}));
    mesh.name=name;mesh.frustumCulled=false;mesh.visible=false;parent.add(mesh);
    const point=new T.Vector3(),prior=new T.Vector3(),tangent=new T.Vector3(),width=new T.Vector3(),face=new T.Vector3();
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
        point.fromArray(state,stateOffset+3*i);
        tangent.fromArray(state,stateOffset+3*Math.min(links,i+1));
        prior.fromArray(state,stateOffset+3*Math.max(0,i-1));
        width.crossVectors(tangent.sub(prior),face).normalize().multiplyScalar(.0055*(i===0?.48:1));
        coords.setXYZ(2*i,point.x-width.x,point.y-width.y,point.z-width.z);
        coords.setXYZ(2*i+1,point.x+width.x,point.y+width.y,point.z+width.z);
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
