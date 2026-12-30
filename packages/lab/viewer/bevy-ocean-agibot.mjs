import {harborBed} from './harbor-sites.mjs';
import {cameraLinkMount,cameraOrbit,cameraTracking} from './generated/scene-projections.mjs';
import {startWalking, supportPlanes, walkingSite, walkingWind} from './agibot-walking.mjs';
import {boardwalkSurfaceFromLayout} from './microduck-ground.mjs';
import {validateScene} from './render-contract.mjs';

async function json(path, signal) {
  const response=await fetch(new URL(path,import.meta.url),{signal});
  if(!response.ok)throw Error('AgiBot Ocean asset unavailable ('+response.status+')');
  return response.json();
}

// Resolve the presentation's fixed visual and optics once. Live frames only
// supply the selected link of the same row-major table sent to ocean_actor_links.
export function bindLinkCamera(camera, anchor, rig) {
  const visual=anchor.mesh&&rig.visuals.find(item=>item.mesh===anchor.mesh);
  const body=visual?visual.body-1:rig.bodyNames.indexOf(anchor.body);
  if(body<0)throw Error('Missing camera link for '+camera.id);
  const [w,x,y,z]=visual?.quaternion??[1,0,0,0];
  const mount=cameraTracking(...(visual?.position??[0,0,0]),x,y,z,w,0,
    anchor.forwardOffset??0,0,0,...camera.forward,...camera.up);
  const {ox,oy,oz}=mount;
  const orbital=camera.mode==='orbit';
  const optics=orbital?mount:cameraTracking(ox,oy,oz,x,y,z,w,0,...camera.offset,...camera.forward,...camera.up);
  let axes=[optics.fx,optics.fy,optics.fz,optics.ux,optics.uy,optics.uz];
  if(orbital){
    const {distance,angle,tilt}=camera.orbit;
    const boom=cameraOrbit(distance,angle,tilt,0,tilt,0,0,0,0,0,0);
    axes=[boom.along,boom.across,boom.up,...camera.up];
  }
  const lens=[optics.ox,optics.oy,optics.oz,...axes,Number(orbital),...camera.offset,camera.fovDegrees];
  const p=3*body,r=9*body;
  return ({positions:t,rotations:m},origin,heading)=>cameraLinkMount(origin[0],origin[1],origin[2],heading,
    t[p],t[p+1],t[p+2],m[r],m[r+1],m[r+2],m[r+3],m[r+4],m[r+5],m[r+6],m[r+7],m[r+8],...lens);
}

export async function openBevyAgiBot({api, world, signal, report, spawn}) {
  const [terrain,presentation,rig]=await Promise.all([
    json('./assets/bevy-hud/ocean/contacts.json',signal),
    json('./agibot-preview/presentation.json',signal),
    json('./agibot-preview/scene.json',signal).then(validateScene),
  ]);
  const walk=boardwalkSurfaceFromLayout(terrain.layout,terrain.roof);
  const {site,heading,heightAt}=walkingSite(walk,spawn,harborBed);
  const origin=new Float32Array(site);
  const cameras=new Map(presentation.cameras.map(camera=>
    [camera.id,bindLinkCamera(camera,presentation.anchors[camera.anchor],rig)]));
  let latest;
  const driver=await startWalking({bodyCount:rig.bodyNames.length,signal,report,
    sampleSupport:supportPlanes(origin,heading,heightAt,terrain.guards),
    sampleWind:walkingWind(origin,heading,()=>[world.get('wind.localEast')??0,world.get('wind.localNorth')??0,0]),
    present(snapshot){
      latest=snapshot;
      api.ocean_actor_links(new Float32Array(snapshot.positions),new Float32Array(snapshot.rotations),origin,heading);
    },
  });
  return {...driver,actions:presentation.actions,camera:id=>cameras.get(id)(latest,origin,heading)};
}
