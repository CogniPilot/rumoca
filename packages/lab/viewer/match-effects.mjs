import {sceneKit as T} from './frames.mjs';
import {enuToScene,linkToScene} from './frames.mjs';
import {breakup} from './match-breakup.mjs';
import {EffectFrame,FleetEmitter,FleetPiece,ImpactEvent,ImpactMotion,ImpactSelection,
  MotorWake,SurfaceEmitter} from './generated/flight.mjs';
import {atmosphere} from './match-particles.mjs';
import {airframeDamage} from './match-damage.mjs';

// Resolve each pair of committed flags once for both mesh and particle draws.
export const pieceFlags=[false,true].map(missile=>[false,true].map(tracer=>FleetPiece({missile,tracer})));

function impactResponse(api) {
  let latest=0,impact,follow=-1,elapsed=-1,health=100,integrity=100;
  const reduced=matchMedia('(prefers-reduced-motion: reduce)');
  return {
    update({arena,focus}){
      const frame=EffectFrame({elapsed:arena.elapsed,previous:elapsed,focus,previousFocus:follow});
      if(frame.rewind)latest=0;
      if(frame.cut)impact=undefined;
      follow=focus;
      const pilot=arena.pilots[focus];
      health=pilot.health;
      integrity=Math.min(...pilot.components);
      elapsed=arena.elapsed;
      for(const e of arena.events){
        const burst=+(e.kind==='burst');
        const hit=ImpactEvent({id:e.id,seen:latest,plane:e.plane,focus,part:e.part??-1,spark:+(e.kind==='spark'),burst});
        latest=hit.nextSeen;
        if(!hit.selected)continue;
        const {strength,side}=ImpactSelection({
          burst,part:e.part,
          previousStrength:impact?.strength??0,interval:e.time-(impact?.time??0)
        });
        if(strength>0)impact={time:e.time,strength,side};
      }
      return frame;
    },
    camera(camera,view){
      const {time:started=0,strength=0,side=0}=impact??{};
      const {enabled,age}=ImpactMotion({elapsed,started,strength,health,integrity,
        reduced:+reduced.matches,sharedView:+(view==='duel')});
      if(!enabled)return;
      const ptr=api.impact_view(elapsed,age,strength,side,health,integrity);
      const [pitch,yaw,roll,x,y,z]=new Float32Array(api.memory.buffer,ptr,6);
      camera.translateX(x).translateY(y).translateZ(z);
      camera.rotateX(pitch).rotateY(yaw).rotateZ(roll);
      camera.updateMatrixWorld();
    }
  };
}

const frames=new URL('./assets/modelica-render/deck.wasm',import.meta.url);
export async function matchEffects(scene,signal,equipment){
  const file=await fetch(frames,{signal});
  if(!file.ok)throw Error('Missing effects evaluator');
  const {instance:{exports:api}}=await WebAssembly.instantiate(await file.arrayBuffer(),{session:{instrument:()=>0}});
  if(signal.aborted)return;
  const response=impactResponse(api);
  const wreck=breakup(scene,api,equipment.damageParts,signal);
  const damage=airframeDamage(equipment.damageParts,signal);
  const pose=new T.Object3D(),at=new T.Vector3(),axis=new T.Vector3();
  const along=new T.Vector3(1,0,0),motor=new T.Quaternion();
  const sources=[];
  let particles;
  function local([forward,left,up]){
    return at.set(forward,up,-left).applyQuaternion(pose.quaternion).add(pose.position);
  }
  function aircraft(i,p,frame,muzzle,source){
    if(!source.active)return;
    linkToScene(frame.poses,0,pose);
    if(source.muzzle)particles.sample('muzzle',local(muzzle),source.seed);
    for(const [part,health] of p.components.entries()){
      const surface=equipment.damageParts?.[part];
      if(!surface)continue;
      const wake=SurfaceEmitter({seat:i,surface:part,health,hasEmitter:+!!surface.emitter});
      if(!wake.active)continue;
      const point=local(wake.useEmitter?surface.emitter:surface.origin);
      particles.wake('body:'+i+':'+part,point,pose.quaternion,wake.seed,health,frame.airspeed??0);
    }
  }
  function released(shot){
    const piece=pieceFlags[+!!shot.missile][+!!shot.tracer];
    if(piece.AIM9X){
      const [x,y,z]=shot.position,[dx,dy,dz]=shot.direction;
      const plume=MotorWake({x,y,z,dx,dy,dz,glow:shot.glow,smoke:shot.smoke});
      if(plume.active){
        enuToScene(plume.east,plume.north,plume.up,at);
        enuToScene(dx,dy,dz,axis);
        motor.setFromUnitVectors(along,axis.normalize());
        particles.wake('motor:'+shot.id,at,motor,shot.id,shot.glow,0,shot);
        return;
      }
    }
    if(piece.Tracer)particles.sample('tracer',enuToScene(...shot.position,at),shot.id);
  }
  return {
    camera(camera,mode){
      wreck.camera(camera,mode);
      response.camera(camera,mode);
    },
    update(data,stations){
      const {sprites,arena,fleet}=data;
      if(sprites && !particles){
        particles=atmosphere(scene,api,sprites,signal);
        damage.texture(sprites);
      }
      const {rewind}=response.update(data);
      damage.draw(data,rewind);
      particles?.begin(arena.elapsed);
      wreck.update(data,particles,rewind);
      const muzzle=stations?.[0];
      for(const [seat,p] of arena.pilots.entries()){
        const source=FleetEmitter({seat,elapsed:arena.elapsed,health:p.health,flash:p.flash,mounted:+!!muzzle});
        sources[seat]=source;
        if(particles)aircraft(seat,p,fleet[seat],muzzle,source);
      }
      if(particles){
        for(const shot of arena.shots)released(shot);
        particles.end(arena.events);
      }
      return sources;
    }
  };
}
