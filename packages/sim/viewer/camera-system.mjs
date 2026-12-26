// Viewer-local camera entities. Tracking supplies the unmodified pose each
// frame. Controls compose with that pose without moving the simulated sensor.
const arrowFlightKeys = {
  ArrowUp: 'Numpad8', ArrowDown: 'Numpad2', ArrowLeft: 'Numpad4', ArrowRight: 'Numpad6',
};
const flightKeys = new Set(['Numpad8','Numpad2','Numpad4','Numpad6','Numpad9','Numpad3']);

export function cameraFlightKey(code, freeView) {
  if (flightKeys.has(code)) return code;
  if (freeView && Object.hasOwn(arrowFlightKeys, code)) return arrowFlightKeys[code];
}

export function modelCameraComponents(view){
  const orbit={...view.orbit};
  const mount={tracked:view.mode==='firstPerson',lockPosition:view.lockPosition,range:orbit.distance??1,
    minDistance:orbit.minDistance,maxDistance:orbit.maxDistance,minTilt:.04,maxTilt:1.4};
  return {mount,orbit};
}

export function cameraSystem(T,camera,describe){
  const entities=new Map(),keys=new Set();
  const delta=new T.Vector3(),inverse=new T.Quaternion();
  const origin=new T.Vector3(),forward=new T.Vector3(),side=new T.Vector3();
  const orientation=new T.Quaternion(),level=new T.Euler();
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
  // Yaw about the mount's up vector. The screen's vertical axis tips
  // forward when looking down and would introduce roll on a sideways drag.
  function aim(up,yaw,pitch){
    if(yaw)camera.rotateOnWorldAxis(up,yaw);
    if(!pitch)return;
    const forward=delta.set(0,0,-1).applyQuaternion(camera.quaternion);
    const elevation=Math.asin(T.MathUtils.clamp(forward.dot(up),-1,1));
    camera.rotateX(T.MathUtils.clamp(elevation+pitch,-1.56,1.56)-elevation);
  }
  function turn(dx,dy){
    const {mount,orbit,look}=active;
    if(free){
      camera.quaternion.copy(free.rotation);
      aim(free.up,-dx,-dy);
      free.rotation.copy(camera.quaternion);
    }else if(mount.tracked){
      look.yaw-=dx;
      look.pitch=T.MathUtils.clamp(look.pitch-dy,-1.53,1.53);
    }else{
      orbit.angle-=dx;
      if(mount.waterline)look.pitch=T.MathUtils.clamp(look.pitch-dy,-1.53,1.53);
      else orbit.tilt=T.MathUtils.clamp(orbit.tilt+dy,mount.minTilt??-1.45,mount.maxTilt);
    }
  }
  function pan(dx,dy,height){
    if(active.mount.lockPosition)return;
    const scale=2*active.mount.range*Math.tan(camera.fov*Math.PI/360)/Math.max(1,height);
    delta.set(-dx,dy,0).multiplyScalar(scale).applyQuaternion(camera.quaternion);
    if(free)free.position.add(delta);
    else{
      if(active.mount.tracked)delta.applyQuaternion(inverse);
      active.pan.add(delta);
      panned=true;
    }
  }
  function zoom(scale){
    const {mount,orbit}=active;
    if(free){
      delta.set(0,0,mount.range*(scale-1)).applyQuaternion(free.rotation);
      free.position.add(delta);
    }else if(mount.tracked||mount.relative){
      active.zoom=T.MathUtils.clamp(active.zoom*scale,.2,2.5);
    }else orbit.distance=T.MathUtils.clamp(orbit.distance*scale,mount.minDistance,mount.maxDistance);
  }
  function projection(defaultFov,near=camera.near){
    const fov=active.mount.tracked&&active.zoom!==1?
      T.MathUtils.clamp(360/Math.PI*Math.atan(active.zoom*Math.tan(defaultFov*Math.PI/360)),10,110):defaultFov;
    if(camera.fov===fov&&camera.near===near)return;
    camera.fov=fov;
    camera.near=near;
    camera.updateProjectionMatrix();
  }
  function place(view){
    const {orbit}=active;
    view.anchor.getWorldPosition(origin);
    view.frame.getWorldQuaternion(orientation);
    // A level orbit tracks heading only. Rotate the aim offset in that same
    // frame so even an off-centre target stays put during a pure roll.
    if(view.mode==='orbit' && orbit.levelHorizon){
      forward.set(1,0,0).applyQuaternion(orientation);
      const heading=forward.x**2+forward.z**2>1e-10 ? Math.atan2(-forward.z,forward.x) : 0;
      orientation.setFromEuler(level.set(-Math.PI/2,heading,0,'YXZ'));
    }
    origin.add(delta.fromArray(view.offset).applyQuaternion(orientation));
    camera.up.fromArray(view.up).applyQuaternion(orientation);
    forward.fromArray(view.forward).applyQuaternion(orientation);
    camera.position.copy(origin);
    if(view.mode==='orbit'){
      side.crossVectors(camera.up,forward);
      const horizontal=orbit.distance*Math.cos(orbit.tilt);
      camera.position.addScaledVector(forward,horizontal*Math.cos(orbit.angle))
        .addScaledVector(side,horizontal*Math.sin(orbit.angle))
        .addScaledVector(camera.up,orbit.distance*Math.sin(orbit.tilt));
    }else{
      origin.add(forward);
    }
    camera.lookAt(origin);
  }
  function apply(range,dt,fast,ground,clearance=.20,guard){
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
      delta.set(axis('Numpad6','Numpad4'),axis('Numpad9','Numpad3'),axis('Numpad2','Numpad8'));
      free.position.addScaledVector(delta.normalize().applyQuaternion(free.rotation),(fast?24:4)*dt);
    }
    if(free){
      camera.position.copy(free.position);
      camera.quaternion.copy(free.rotation);
      camera.up.copy(free.up);
    }
    guard?.(camera);
    // Resolve the final observer position, including panned mounts and free flight.
    const eye=camera.position;
    const floor=(ground?.(eye.x,eye.y)??-Infinity)+(free ? .20 : clearance);
    if(eye.z<floor){
      const lift=floor-eye.z;
      eye.z=floor;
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
      else if(legacy)Object.assign(entity.look,{yaw:legacy.yaw,pitch:legacy.pitch+(key==='ballast'?.12:0)});
      entity.zoom=row.zoom??zoom.get(key)??1;
      const offset=row.pan??pan.get(key);
      if(offset)entity.pan.fromArray(offset);
    }
    active=null;
  }
  return {select,reset,remove,turn,pan,zoom,projection,place,apply,keys,snapshot,restore};
}
