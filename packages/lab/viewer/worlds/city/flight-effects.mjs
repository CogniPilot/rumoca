import {sceneKit as T} from '../../frames.mjs';
import {threeMaterials} from '../../surface-appearance.mjs';

import volumes from '../../vehicle-volumes.json' with {type:'json'};
import {bindHinges} from '../../linked-visual.mjs';
import {bindOpaqueDepth} from '../../opaque-depth.mjs';
import {cloudField} from '../../earth-clouds.mjs';
import {FlowBounds,FlowLight,ImpactBounds,Proxy as volumeProxy} from '../../generated/flight.mjs';

// A formation shares the same periodic density field as the sky. A
// projector created while switching renderers owns its texture separately.
const fields = new WeakMap();
function bindField(T,material,scene) {
  const sky=scene.userData.cloudLight?.clouds?.volume;
  if(sky?.isData3DTexture) {
    material.uniforms.vaporField={value:sky};
    return;
  }
  let field=fields.get(scene);
  if(!field) {
    field={texture:cloudField(T),users:0};
    fields.set(scene,field);
  }
  field.users++;
  material.uniforms.vaporField={value:field.texture};
  const release=()=>{
    material.removeEventListener('dispose',release);
    if(--field.users===0) {
      fields.delete(scene);
      field.texture.dispose();
    }
  };
  material.addEventListener('dispose',release);
}

function webglVolume(T, {sphere,instances,priority}, uniforms, scene) {
  // The eye can be inside the plume. Rasterize exits and recover entry depth per ray.
  const geometry = sphere ? new T.SphereGeometry(.5,32,24) : new T.BoxGeometry(1,1,1);
  if(instances>1) {
    geometry.isInstancedBufferGeometry=true;
    geometry.instanceCount=instances;
  }
  const mesh = new T.Mesh(geometry, new T.ShaderMaterial({
    uniforms:{...uniforms}, side: sphere ? T.FrontSide : T.BackSide,
    transparent:true, depthWrite:false,
    fragmentShader:threeMaterials.FlowFragmentStage, vertexShader:threeMaterials.FlowVertexStage,
  }));
  mesh.renderOrder=priority;
  bindField(T,mesh.material,scene);
  return mesh;
}

function volume(parent, kind, scene) {
  const uniforms = {
    solidDepth:{value:null}, clipToSolid:{value:false},
    solarSine:{value:1}, moonlight:{value:0},
    sunlight:{value:new T.Vector3(0,1,0)}, localSun:{value:new T.Vector3(0,1,0)},
    layerHeight:{value:1}, cloudStorm:{value:0},
    waterImpact:{value:0}, floorY: {value:-1}, kind: {value: kind}, strength: {value: 0}, time: {value: 0}, eye: {value: new T.Vector3()},
  };
  const proxy=volumeProxy({kind});
  const clipped=proxy.clipped>0;
  const mesh = T.native ? new T.Object3D() : webglVolume(T,proxy,uniforms,scene);
  const releaseDepth = !T.native && clipped ? bindOpaqueDepth(scene,mesh) : null;
  if(T.native)mesh.userData.webGLView=(gl,node,signal,view)=>{
    const child=webglVolume(gl,proxy,uniforms,view);
    const release=clipped && bindOpaqueDepth(view,child,gl);
    node.add(child);
    signal.addEventListener('abort',()=>{
      if(release)release();
      child.removeFromParent();
      child.geometry.dispose();
      child.material.dispose();
    },{once:true});
  };
  const inverse=new T.Matrix4();
  mesh.userData.flightVolume = T.native ? uniforms : true;
  mesh.visible = false;
  parent.add(mesh);
  return {
    mesh, uniforms,
    draw(camera, strength, time) {
      mesh.visible = strength > 0;
      if (!mesh.visible) return;
      mesh.updateWorldMatrix(true, false);
      inverse.copy(mesh.matrixWorld).invert();
      uniforms.eye.value.copy(camera.position).applyMatrix4(inverse);
      const light=scene.userData.cloudLight;
      if(light?.sun && light.moon && clipped){
        const {sun,moon}=light;
        uniforms.solarSine.value=sun.z;
        uniforms.moonlight.value=moon.z;
        const key=FlowLight({sunE:sun.x,sunN:sun.y,sunU:sun.z,moonE:moon.x,moonN:moon.y,
          moonU:moon.z,altitude:mesh.matrixWorld.elements[13]});
        uniforms.sunlight.value.set(key.x,key.y,key.z);
        uniforms.localSun.value.copy(uniforms.sunlight.value).transformDirection(inverse);
        uniforms.cloudStorm.value=light.clouds?.strength ?? 0;
        uniforms.layerHeight.value=key.layerHeight;
      }
      uniforms.time.value = time;
      uniforms.strength.value = strength;
    },
    dispose() {
      releaseDepth?.();
      mesh.removeFromParent();
      mesh.geometry?.dispose();
      mesh.material?.dispose();
    },
  };
}

// The local +X axis points forward, +Y up and +Z to starboard.
function bindVolume(scene, body, spec, read, fleet) {
  const box = volume(body, spec.kind, scene);
  box.mesh.userData.fleetVolume = fleet;
  const channels = {...spec};
  const value = (name, fallback=0) => {
    const sample = name && read(name);
    return Number.isFinite(sample) ? sample : fallback;
  };
  return {
    dispose:box.dispose,
    draw(camera, distance, time) {
      channels.distance=distance;
      channels.drive=value(spec.drive);
      channels.stopAt=value(spec.stopAt,-1);
      channels.lengthDrive=value(spec.lengthDrive);
      channels.spreadDrive=value(spec.spreadDrive);
      const bounds=FlowBounds(channels);
      if (bounds.strength) {
        box.mesh.scale.set(bounds.scaleX,bounds.scaleY,bounds.scaleZ);
        box.mesh.position.set(bounds.x,bounds.y,bounds.z);
      }
      box.draw(camera,bounds.strength,time);
    },
  };
}

function bindAirframe(scene, airframe, signal, read, model, fleet) {
  const boxes = volumes.filter(v => (!fleet || v.fleet) && (v.entity === model || v.entity === 'RumPakStd.' + model))
    .map(spec => bindVolume(scene, airframe, spec, read, fleet));
  const poseHinges = bindHinges(airframe, read);
  const source = new T.Vector3();
  signal.addEventListener('abort', () => {
    for (const box of boxes) box.dispose();
  }, {once:true});
  return (camera, time) => {
    poseHinges();
    const distance = airframe.getWorldPosition(source).distanceTo(camera.position);
    for (const box of boxes) box.draw(camera, distance, time);
    return source;
  };
}

export function mountFleetEffects(airframe, signal, model) {
  let sample;
  const draw = bindAirframe(airframe.parent, airframe, signal, name => sample?.[name], model, true);
  return (camera, time, outputs) => {
    sample = outputs;
    draw(camera, time);
  };
}

export function mountFlightEffects(scene, airframe, signal, read, model) {
  scene.userData.flightEffects=true;
  const draw = bindAirframe(scene, airframe, signal, read, model, false);
  const impact = volume(scene,2,scene);
  signal.addEventListener('abort', () => impact.dispose(), {once:true});
  return (camera, time, elapsed=-1) => {
    const source = draw(camera,time);
    const bounds=ImpactBounds({crashTime:read('crashTime')??-1,ditchTime:read('ditchTime')??-1,
      height:read('heightAboveAirport')??0,clock_s:time,elapsed,
      sourceX:source.x,sourceY:source.y,sourceZ:source.z});
    if (bounds.strength) {
      impact.uniforms.waterImpact.value=bounds.water;
      impact.mesh.scale.set(bounds.diameter,bounds.vertical,bounds.diameter);
      impact.mesh.position.set(bounds.x,bounds.y,bounds.z);
      impact.uniforms.floorY.value=bounds.floorY;
    }
    impact.draw(camera,bounds.strength,bounds.age);
  };
}
