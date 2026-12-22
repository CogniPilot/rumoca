import './bathymetry.js';
import {startWalking, supportPlanes, walkingWind} from './agibot-walking.mjs';
import {boardwalkSurfaceFromLayout} from './microduck-ground.mjs';
import {validateScene} from './render-contract.mjs';

async function json(path, signal) {
  const response=await fetch(new URL(path,import.meta.url),{signal});
  if(!response.ok)throw Error('AgiBot Ocean asset unavailable ('+response.status+')');
  return response.json();
}

function rotate(matrix, offset, vector) {
  return [0,3,6].map(i=>vector[0]*matrix[offset+i]+vector[1]*matrix[offset+i+1]+vector[2]*matrix[offset+i+2]);
}

function rotateLocal([w,x,y,z],[a,b,c]) {
  const dot=x*a+y*b+z*c, scalar=w*w-x*x-y*y-z*z;
  return [scalar*a+2*(dot*x+w*(y*c-z*b)),
    scalar*b+2*(dot*y+w*(z*a-x*c)),scalar*c+2*(dot*z+w*(x*b-y*a))];
}

function cameraState(snapshot, origin, heading, presentation, rig, firstPerson) {
  const camera=presentation.cameras.find(view=>view.mode===(firstPerson?'firstPerson':'orbit'));
  const anchor=presentation.anchors[camera.anchor];
  const visual=anchor.mesh&&rig.visuals.find(item=>item.mesh===anchor.mesh);
  const body=visual?visual.body-1:rig.bodyNames.indexOf(anchor.body);
  const {positions,rotations}=snapshot;
  const cos=Math.cos(heading),sin=Math.sin(heading);
  const world=([x,y,z])=>[cos*x-sin*y,sin*x+cos*y,z];
  const bodyVector=vector=>world(rotate(rotations,9*body,visual?rotateLocal(visual.quaternion,vector):vector));
  const local=positions.slice(3*body,3*body+3);
  if(visual){
    const offset=rotateLocal(visual.quaternion,[anchor.forwardOffset??0,0,0]);
    const point=rotate(rotations,9*body,visual.position.map((value,i)=>value+offset[i]));
    point.forEach((value,i)=>{local[i]+=value;});
  }
  const anchorOffset=firstPerson?bodyVector(camera.offset):world(camera.offset);
  const target=world(local).map((value,i)=>value+origin[i]+anchorOffset[i]);
  if(firstPerson){
    const forward=bodyVector(camera.forward),up=bodyVector(camera.up);
    return {eye:target,look:target.map((value,i)=>value+forward[i]),up,fov:camera.fovDegrees};
  }
  const {angle,tilt,distance}=camera.orbit,horizontal=distance*Math.cos(tilt);
  const offset=world([horizontal*Math.cos(angle),horizontal*Math.sin(angle),distance*Math.sin(tilt)]);
  return {eye:target.map((value,i)=>value+offset[i]),look:target,up:camera.up,fov:camera.fovDegrees};
}

export async function openBevyAgiBot({api, world, signal, report, spawn}) {
  const [terrain,presentation,rig]=await Promise.all([
    json('./assets/bevy-hud/ocean/contacts.json',signal),
    json('./agibot-preview/presentation.json',signal),
    json('./agibot-preview/scene.json',signal).then(validateScene),
  ]);
  const walk=boardwalkSurfaceFromLayout(terrain.layout,terrain.roof);
  const [first,next]=walk.centerline;
  const ramp=spawn==='island-ramp'&&walk.ramp?.patches.find(p=>p.alongX&&!p.step&&p.sw>p.se);
  const [e,n]=ramp?[ramp.x0+.4,(ramp.y0+ramp.y1)/2]:first;
  const heading=ramp?0:Math.atan2(next[1]-first[1],next[0]-first[0]);
  const origin=new Float32Array([e,n,walk.heightAt(e,n)??walk.deckHeight]);
  function height(east,north,up,slope){
    const deck=walk.heightAt(east,north,slope,up);
    return deck!==null&&up>=deck-.2?deck:globalThis.harborBed.surfaceHeight(east,north,slope);
  }
  let latest;
  const driver=await startWalking({bodyCount:rig.bodyNames.length,signal,report,
    sampleSupport:supportPlanes(origin,heading,height,terrain.guards),
    sampleWind:walkingWind(origin,heading,()=>[world.get('wind.localEast')??0,world.get('wind.localNorth')??0,0]),
    present(snapshot){
      latest=snapshot;
      api.ocean_actor_links(new Float32Array(snapshot.positions),new Float32Array(snapshot.rotations),origin,heading);
    },
  });
  return {...driver,actions:presentation.actions,camera:mode=>cameraState(latest,origin,heading,presentation,rig,mode==='agibot-fpv')};
}
