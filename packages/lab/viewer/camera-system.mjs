import {
  cameraAdjustment, cameraAim, cameraClearance, cameraEye, cameraGesture, cameraLens, cameraMotion,
  cameraOrbit, cameraPan, cameraRotate, cameraTracking, cameraZoom,
} from './generated/scene-projections.mjs';
import {cameraControls as controls} from './gui-actions.mjs';

const {maxTilt,defaultMinTilt,clearance:defaultClearance}=cameraGesture(0,0,0,0,0,0);
const {right,left,up,down,forward,backward}=controls;
const flightKeys = new Set([right,left,up,down,forward,backward]);
const arrowFlightKeys = new Map(controls.arrows.map((key,i)=>[key,[right,left,forward,backward][i]]));

export function cameraFlightKey(code, freeView) {
  if (flightKeys.has(code)) return code;
  if (freeView) return arrowFlightKeys.get(code);
}

export function modelCameraComponents(view){
  const orbit={...view.orbit};
  const mount={tracked:view.mode==='firstPerson',lockPosition:view.lockPosition,range:orbit.distance??1,
    minDistance:orbit.minDistance,maxDistance:orbit.maxDistance,minTilt:-maxTilt,maxTilt};
  return {mount,orbit};
}

export function cameraSystem(T,camera,describe){
  const entities=new Map(),keys=new Set();
  const delta=new T.Vector3(),inverse=new T.Quaternion();
  const origin=new T.Vector3(),orientation=new T.Quaternion();
  let active,free,panned=false;
  const freePose=()=>({position:camera.position.clone(),rotation:camera.quaternion.clone(),up:camera.up.clone()});
  function select(id){
    if(active?.id===id)return active;
    keys.clear();
    panned=false;
    free=null;
    let entity=entities.get(id);
    if(!entity){
      const {mount,orbit}=describe(id);
      entity={id,mount,orbit,look:{yaw:0,pitch:0},pan:new T.Vector3(),zoom:1};
      entities.set(id,entity);
    }
    active=entity;
    if(active.mount.freeFlight)free=freePose();
    return entity;
  }
  function reset(id){
    entities.delete(id);
    active=null;
    return select(id);
  }
  function remove(id){
    entities.delete(id);
    if(active?.id===id){
      active=null;
      free=null;
      keys.clear();
    }
  }
  function aim(up,yaw,pitch){
    if(!yaw&&!pitch)return;
    const q=camera.quaternion;
    const {x,y,z,w}=cameraAim(q.x,q.y,q.z,q.w,up.x,up.y,up.z,yaw,pitch);
    q.set(x,y,z,w);
  }
  function adjustment(){
    const {tracked,waterline,relative,lockPosition}=active.mount;
    return cameraAdjustment(Number(!!tracked),Number(!!waterline),Number(!!relative),
      Number(!!lockPosition),Number(!!free));
  }
  function turn(dx,dy){
    const {mount,orbit,look}=active;
    if(free){
      camera.quaternion.copy(free.rotation);
      aim(free.up,-dx,-dy);
      free.rotation.copy(camera.quaternion);
    }else{
      const {yawLook,pitchLook}=adjustment();
      const {yaw,pitch}=cameraRotate(yawLook?look.yaw:orbit.angle,pitchLook?look.pitch:orbit.tilt,
        dx,dy,pitchLook,mount.minTilt??defaultMinTilt,mount.maxTilt??maxTilt);
      if(yawLook)look.yaw=yaw;
      else orbit.angle=yaw;
      if(pitchLook)look.pitch=pitch;
      else orbit.tilt=pitch;
    }
  }
  function pan(dx,dy,height){
    const {panEnabled,panLocal,freeMove}=adjustment();
    if(!panEnabled)return;
    const {panScale}=cameraLens(camera.fov,camera.aspect,1,active.mount.range,height);
    const {right,up}=cameraPan(dx,dy,panScale);
    delta.set(right,up,0).applyQuaternion(camera.quaternion);
    if(freeMove)free.position.add(delta);
    else{
      if(panLocal)delta.applyQuaternion(inverse);
      active.pan.add(delta);
      panned=true;
    }
  }
  function zoom(scale){
    const {mount,orbit}=active;
    const {lens,freeMove}=adjustment();
    const {range,level,travel}=cameraZoom(scale,orbit.distance??0,mount.minDistance??0,
      mount.maxDistance??Infinity,active.zoom,mount.range);
    if(freeMove){
      delta.set(0,0,travel).applyQuaternion(free.rotation);
      free.position.add(delta);
    }else if(lens)active.zoom=level;
    else orbit.distance=range;
  }
  function projection(defaultFov,near=camera.near){
    const {vertical:fov,level}=cameraLens(defaultFov,camera.aspect,active.mount.tracked?active.zoom:1,0,1);
    if(active.mount.tracked)active.zoom=level;
    if(camera.fov===fov&&camera.near===near)return;
    camera.fov=fov;
    camera.near=near;
    camera.updateProjectionMatrix();
  }
  function place(view, floor=-Infinity, yaw=0, lift=0){
    const {orbit}=active;
    view.anchor.getWorldPosition(origin);
    const q=view.frame.getWorldQuaternion(orientation);
    const orbital=view.mode==='orbit';
    const {ox,oy,oz,fx,fy,fz,ux,uy,uz}=cameraTracking(origin.x,origin.y,origin.z,q.x,q.y,q.z,q.w,
      Number(orbital&&!!orbit.levelHorizon),...view.offset,...view.forward,...view.up);
    camera.up.set(ux,uy,uz);
    if(!orbital){
      camera.position.set(ox,oy,oz);
      camera.lookAt(origin.set(ox,oy,oz).add(delta.set(fx,fy,fz)));
      return;
    }
    const bounded=Number.isFinite(floor);
    const boom=cameraOrbit(orbit.distance,orbit.angle,orbit.tilt,lift,active.mount.maxTilt??maxTilt,
      Number(bounded),bounded?floor:0,uy,oy,active.pan.y,yaw);
    const eye=cameraEye(ox,oy,oz,fx,fy,fz,ux,uy,uz,boom.along,boom.across,boom.up);
    camera.position.set(eye.x,eye.y,eye.z);
    camera.lookAt(origin.set(ox,oy,oz));
    if(bounded)camera.position.y=cameraClearance(eye.y,boom.minimumHeight,0,0).height;
    if(boom.correction)camera.rotateX(boom.correction);
  }
  function apply(range,dt,fast,ground,clearance=defaultClearance,guard){
    const {mount,pan,look}=active;
    if(mount.lockPosition){
      aim(camera.up,look.yaw,look.pitch);
      return;
    }
    if(mount.tracked){
      inverse.copy(camera.quaternion).invert();
      camera.position.add(delta.copy(pan).applyQuaternion(camera.quaternion));
    }else{
      mount.range=range;
      camera.position.add(pan);
    }
    aim(camera.up,look.yaw,look.pitch);
    if(keys.size){
      free??=freePose();
      const motion=new Set(Array.from(keys,code=>cameraFlightKey(code,mount.freeFlight)));
      const axis=(a,b)=>Number(motion.has(a))-Number(motion.has(b));
      const {dx,dy,dz}=cameraMotion(axis(controls.right,controls.left),axis(controls.up,controls.down),
        axis(controls.backward,controls.forward),0,dt,Number(!!fast),0);
      free.position.add(delta.set(dx,dy,dz).applyQuaternion(free.rotation));
    }
    if(free){
      camera.position.copy(free.position);
      camera.quaternion.copy(free.rotation);
      camera.up.copy(free.up);
    }
    guard?.(camera);
    // Resolve the final observer position, including panned mounts and free flight.
    const eye=camera.position;
    const floor=ground?.(eye.x,eye.y);
    const bounded=Number.isFinite(floor) ? cameraClearance(eye.z,floor,clearance,Number(!!free)) : undefined;
    if(bounded?.lift>0){
      const {lift,height}=bounded;
      eye.z=height;
      if(free)free.position.z=eye.z;
      else if(panned){
        // Discard blocked drag so reversing immediately lifts the eye off the ground.
        delta.set(0,0,lift);
        if(mount.tracked)delta.applyQuaternion(inverse);
        pan.add(delta);
      }
    }
    panned=false;
  }
  function snapshot(){
    return {views:Array.from(entities,([key,{orbit,look,pan,zoom}])=>
      [key,{...orbit,look,pan:pan.toArray(),zoom}])};
  }
  function restore(saved,fallback){
    if(!saved)return;
    const entries=saved.views??(Number.isFinite(saved.distance)?[[fallback,saved]]:[]);
    const pan=new Map(saved.pan),zoom=new Map(saved.zoom);
    for(const [key,row] of entries){
      const entity=select(key);
      const {angle,tilt,distance}=row;
      Object.assign(entity.orbit,{angle,tilt,distance});
      const legacy=key==='motorCabin'?saved.cabinLook:key==='ballast'?saved.skipper:null;
      if(row.look)Object.assign(entity.look,row.look);
      else if(legacy)Object.assign(entity.look,{yaw:legacy.yaw,pitch:legacy.pitch+(key==='ballast'?controls.legacyPitch:0)});
      entity.zoom=row.zoom??zoom.get(key)??1;
      const offset=row.pan??pan.get(key);
      if(offset)entity.pan.fromArray(offset);
    }
    active=null;
  }
  return {select,reset,remove,turn,pan,zoom,projection,place,apply,keys,snapshot,restore};
}
