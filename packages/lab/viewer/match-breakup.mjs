import {sceneKit as T} from './frames.mjs';
import {enuToScene} from './frames.mjs';
import {BreakupEmitter,BreakupEvent,BreakupPiece,FragmentFrame,FragmentStart,FragmentSupport,SpectatorFrame} from './generated/flight.mjs';
import {groundAt,groundSupport} from './terrain-support.mjs';

function fragment(body,part,scene){
  const group=new T.Group();
  group.name='Separated surface';
  const [x,y,z]=part.origin;
  const origin=new T.Vector3(x,z,-y);
  const inverse=body.matrixWorld.clone().invert();
  for(const name of part.nodes){
    const source=body.getObjectByName(name);
    if(!source)continue;
    const piece=source.clone();
    const matrix=inverse.clone().multiply(source.matrixWorld);
    matrix.decompose(piece.position,piece.quaternion,piece.scale);
    piece.position.sub(origin);
    piece.visible=true;
    group.add(piece);
  }
  group.position.copy(body.localToWorld(origin));
  group.quaternion.copy(body.quaternion);
  scene.add(group);
  return group;
}

function remains(body,parts,scene){
  // Share the original mesh buffers. No flying body, input or collision
  // entity is created for an object retired by the simulation.
  const hull=body.clone();
  hull.name='Retired body';
  hull.visible=true;
  for(const part of parts){
    for(const name of part.nodes??[]){
      hull.getObjectByName(name)?.removeFromParent();
    }
  }
  scene.add(hull);
  return hull;
}

export function breakup(scene,api,parts=[],signal){
  const objects=[];
  let last=0,subject,watching=false;
  const forward=new T.Vector3(),offset=new T.Vector3(),eye=new T.Vector3();
  const reduced=matchMedia('(prefers-reduced-motion: reduce)');
  function clear(){
    for(const obj of objects)obj.mesh.removeFromParent();
    objects.length=0;
    last=0;
  }
  signal.addEventListener('abort',clear,{once:true});
  function sample(t,index,velocity,height,id){
    const ptr=api.breakup_view(t,index,...velocity,height,id);
    return new Float32Array(api.memory.buffer,ptr,14);
  }
  function add(event,mesh,index,floor){
    const start=mesh.position.clone();
    const rotation=mesh.quaternion.clone();
    const direction=new T.Vector3(1,0,0).applyQuaternion(rotation);
    const {yaw,clearance}=FragmentStart({east:direction.x,north:-direction.z,altitude:start.y,ground:floor});
    const level=new T.Quaternion().setFromAxisAngle(new T.Vector3(0,1,0),yaw);
    const roll=parts[index-1]?.restRoll;
    if(roll)level.multiply(new T.Quaternion().setFromAxisAngle(new T.Vector3(1,0,0),roll));
    objects.push({event,mesh,index,floor,height:clearance,start,rotation,level,
      support:groundSupport(mesh)});
  }
  function spawn(event,{bodies,fleet,arena}){
    const body=bodies[event.plane],frame=fleet[event.plane];
    const plan=BreakupEvent({id:event.id,seen:last,detach:+(event.kind==='detach'),
      lost:+(event.kind==='out'),fuel:+(event.kind==='fuel'),altitude:frame.poses[2],clearance:frame.height});
    last=plan.nextSeen;
    if(!plan.spawn)return;
    body.updateWorldMatrix(true,true);
    if(plan.hull)add(event,remains(body,parts,scene),0,plan.ground);
    for(const [surface,part] of parts.entries()){
      if(!part.nodes)continue;
      const {release,piece}=BreakupPiece({hull:plan.hull,part:event.part??-1,surface,
        health:arena.pilots[event.plane].components[surface]});
      if(release)add(event,fragment(body,part,scene),piece,plan.ground);
    }
  }
  function move(obj,particles,frame){
    const {event,mesh,index,height,start,rotation}=obj;
    const v=sample(frame.age,index,event.velocity,height,event.id);
    mesh.position.copy(start).add(enuToScene(v[0],v[1],v[2],offset));
    mesh.quaternion.copy(rotation);
    mesh.rotateX(v[3]).rotateZ(v[4]).rotateY(v[5]);
    mesh.visible=v[11]>0;
    if(v[12]>0)mesh.quaternion.slerp(obj.level,v[12]);
    const {support,settled}=FragmentSupport({visible:v[11],altitude:mesh.position.y,ground:obj.floor,contact:v[13],rest:v[12]});
    if(support){
      obj.ground??=groundAt(scene,mesh.position,obj.floor);
      obj.support(obj.ground,!!settled);
    }
    if(frame.subject){
      subject=mesh;
      enuToScene(v[6],v[7],v[8],eye);
    }
    if(!particles||!mesh.visible)return;
    const id='event:'+event.id+':'+index;
    const [eastSpeed,northSpeed,climb]=event.velocity;
    const {burning,level,speed,trail}=BreakupEmitter({
      fire:v[9],smoke:v[10],onGround:v[13],eastSpeed,northSpeed,climb
    });
    if(burning)particles.wake(id,mesh.position,mesh.quaternion,event.id+index,level,speed);
    if(trail>0)particles.trail(id,0,mesh.position,trail);
  }
  function update(data,particles,rewind){
    const {arena,focus,watchSince,bodies}=data;
    if(rewind)clear();
    subject=undefined;
    for(const e of arena.events)spawn(e,data);
    for(let i=objects.length-1;i>=0;i--){
      const obj=objects[i];
      const frame=FragmentFrame({elapsed:arena.elapsed,started:obj.event.time,piece:obj.index,plane:obj.event.plane,focus});
      if(frame.retire){
        obj.mesh.removeFromParent();
        objects.splice(i,1);
      }else move(obj,particles,frame);
    }
    const view=SpectatorFrame({elapsed:arena.elapsed,since:watchSince??-1,
      health:arena.pilots[focus].health,reduced:+reduced.matches});
    watching=!!view.watching;
    if(!view.live)return;
    subject=bodies[focus];
    forward.set(1,0,0).applyQuaternion(subject.quaternion);
    const v=sample(view.age,-1,[forward.x,-forward.z,0],data.fleet[focus].height,focus);
    enuToScene(v[6],v[7],v[8],eye);
  }
  function camera(view,mode){
    if(!subject||!watching||mode!=='follow')return;
    view.up.set(0,1,0);
    view.position.copy(subject.position).add(eye);
    view.lookAt(subject.position);
    view.updateMatrixWorld();
  }
  return {update,camera};
}
