import * as T from '../../vendor/three.module.mjs';

const elements = [
  {channel: 'leftWingDamage', parts: ['Blended_wing_Left','Tip_rail_Left','Navigation_lens_Left'], links: ['LeadingEdgeLeft','FlaperonLeft'], side: -1},
  {channel: 'rightWingDamage', parts: ['Blended_wing_Right','Tip_rail_Right','Navigation_lens_Right'], links: ['LeadingEdgeRight','FlaperonRight'], side: 1},
  {channel: 'leftStabilatorDamage', links: ['StabilatorLeft'], side: -1},
  {channel: 'rightStabilatorDamage', links: ['StabilatorRight'], side: 1},
  {channel: 'finDamage', links: ['Rudder'], fin:true, side:0,
    parts:['Swept_fixed_fin','Vertical_tail_cap','Fin_static_wick','Fin_static_wick001','TailPosition','TailStrobe']},
  {channel: 'noseGearIntegrity', links: ['NoseGear','NoseWheel','NoseGearDoor'], gear: true, side: 0},
  {channel: 'leftGearIntegrity', links: ['MainGearLeft','MainWheelLeft','MainGearDoorLeft'], gear: true, side: -1},
  {channel: 'rightGearIntegrity', links: ['MainGearRight','MainWheelRight','MainGearDoorRight'], gear: true, side: 1},
  {channel: 'crashTime', links: ['Canopy'], cockpit: true, side: .35},
];

function groundAt(scene, point, fallback) {
  const ground=[];
  scene.traverse(node=>{
    if(node.isMesh && /terrain|surveyed_asphalt/i.test(node.name))ground.push(node);
  });
  const top=point.clone();
  top.y+=500;
  const ray=new T.Raycaster(top,new T.Vector3(0,-1,0));
  return ray.intersectObjects(ground,false)[0]?.point.y ?? fallback;
}

function breakPart(scene, aircraft, {nodes,side,fin}, time, floor) {
  const fragment = new T.Group();
  const bounds=new T.Box3();
  for(const node of nodes)bounds.expandByObject(node,true);
  bounds.getCenter(fragment.position);
  fragment.quaternion.copy(aircraft.quaternion);
  fragment.userData.debris=true;
  scene.add(fragment);
  for(const node of nodes)fragment.attach(node);
  const start=fragment.quaternion.clone();
  const origin=fragment.position.clone();
  const forward=new T.Vector3(1,0,0).applyQuaternion(start);
  const level=new T.Quaternion().setFromAxisAngle(new T.Vector3(0,1,0),Math.atan2(-forward.z,forward.x));
  const slide=new T.Vector3(-1,0,side*1.8).applyQuaternion(level);
  if(fin)level.multiply(new T.Quaternion().setFromAxisAngle(new T.Vector3(1,0,0),Math.PI/2));
  const ground=groundAt(scene,origin.clone().add(slide),floor);
  return {fragment,time,start,origin,slide,level,ground,bounds};
}

// Settle the broad face on the terrain. The lowest vertex, not the
// aircraft origin or a bounding sphere, determines support height.
function moveDebris(piece, clock) {
  if(piece.settled)return;
  const {fragment,time,start,origin,slide,level,ground,bounds}=piece;
  const age=Math.max(0,clock-time);
  const progress=T.MathUtils.smoothstep(age,0,.46);
  fragment.quaternion.slerpQuaternions(start,level,progress);
  fragment.position.copy(origin).addScaledVector(slide,progress);
  fragment.position.y+=.9*age-4.905*age*age;
  fragment.updateMatrixWorld(true);
  const bottom=bounds.setFromObject(fragment,true).min.y;
  if(bottom<=ground){
    fragment.position.y+=ground-bottom;
    piece.settled=progress===1;
  }
}

export function mountFlightDamage(scene,aircraft,visual,links,read,signal) {
  const parts = elements.map(element => ({
    ...element,
    nodes: [...(element.parts ?? []).map(name => visual.body.getObjectByName(name)),
      ...element.links.map(name => visual.links[links.indexOf(name)])].filter(Boolean),
  }));
  const debris = [];
  const burnt = [];
  const mounts = parts.flatMap(part=>part.nodes.map(node=>({
    node,parent:node.parent,position:node.position.clone(),rotation:node.quaternion.clone(),scale:node.scale.clone(),
  })));
  function restore() {
    for (const piece of debris.splice(0)) piece.fragment.removeFromParent();
    for (const {node,material} of burnt.splice(0)) {
      node.material.dispose();
      node.material=material;
    }
    for (const {node,parent,position,rotation,scale} of mounts) {
      if (node.parent===parent) continue;
      parent.add(node);
      node.position.copy(position);
      node.quaternion.copy(rotation);
      node.scale.copy(scale);
    }
    for (const part of parts) part.detached=false;
  }
  function scorchCockpit() {
    for (const name of ['HUDDisplay','LeftDisplay','RightDisplay','Cockpit_tub','Instrument_panel']) {
      const node = visual.body.getObjectByName(name);
      if (!node?.isMesh) continue;
      burnt.push({node,material:node.material});
      const material = node.material = node.material.clone();
      material.color.multiplyScalar(.19);
      if (material.emissiveIntensity !== undefined) material.emissiveIntensity = 0;

    }
  }
  signal.addEventListener('abort',restore,{once:true});
  return {restore, draw(time) {
    const crashed = read('crashTime')>=0;
    for (const part of parts) {
      if (part.detached || !part.nodes.length) continue;
      const reading = read(part.channel);
      const broken = part.cockpit ? crashed : part.gear ? reading<.09 : reading>=1;
      if (!broken) continue;
      part.detached = true;
      if (part.cockpit) scorchCockpit();
      debris.push(breakPart(scene,aircraft,part,time,aircraft.position.y-read('heightAboveAirport')));
    }
    for (const piece of debris) moveDebris(piece,time);
  }};
}
