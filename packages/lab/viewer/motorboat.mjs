import {bindCruiserGlass,bindCruiserCabin,bindCruiserPanel,bindCruiserPool,
  cruiserSurvey,cruiserVertex,cruiserSection,cruiserStation,bottomFixture,deckHit,
  cruiserDownlight,cruiserFoil,cruiserLeg,cruiserBlade,cruiserHelm,cruiserDrivePose,cruiserBreach,cruiserInflow,
  floodForcing,floodDatum,floodVertex,floodCover,floodRunnel,CruiserLightVertexStage,
  CruiserLightFragmentStage,bindSearchlightDepth} from './generated/earth-materials.mjs';
import {deckReflection} from './marine-finishes.mjs';
import {compartmentWater} from './compartment-water.mjs';
import {boatAnchorView} from './boat-anchor.mjs';
import {liftMechanism,liftX,hingeY,davitReach,tipZ,bridleHeight} from './stern-lift.mjs';
import {showInLowWaterCapture} from './render-layers.mjs';
import {sonarMount} from './cruiser-sonar-view.mjs';
import {loadVehicleShell,vehicleShell} from './vehicle-assets.mjs';

const cruiserModel='sundancer-320';
export function preloadSundancer(){return loadVehicleShell(cruiserModel);}

const {stations:hullSections,spacing,sides,fixtures,strut,decks}=cruiserSurvey;
const bowX=hullSections.at(-1)[0];
const xyz=({x,y,z})=>[x,y,z];
const interpolate=(a,b,t)=>a+(b-a)*t;
function hullSection(x){
  const index=hullSections.findIndex((row,i)=>i&&row[0]>=x);
  if(index<0)return hullSections.at(-1);
  const {halfBeam,top,keel}=cruiserStation(x,...hullSections[index-1],...hullSections[index]);
  return [x,halfBeam,top,keel];
}
const hullLamps=sides.flatMap(([side])=>fixtures.map(([station,fraction,starboard,port])=>{
  const lens=bottomFixture(...hullSection(station),bowX,side,fraction,.023);
  return {...lens,...cruiserDownlight(lens.x,lens.y,starboard,port)};
}));
const [bow,port,starboard]=cruiserSurvey.cameras.map(([station,side,fraction,clearance,...target])=>
  [xyz(bottomFixture(...hullSection(station),bowX,side,fraction,clearance)),target]);
const [stern,keel]=cruiserSurvey.fixedCameras.map(row=>[row.slice(0,3),row.slice(3)]);
// The bow port looks straight ahead parallel to the centreline.
bow[1][1]=bow[0][1];
export const cruiserUnderwaterViews={
  motorBow:bow,motorStern:stern,motorPort:port,motorStarboard:starboard,motorKeel:[...keel,[1,0,0]]
};
function foilLoft(T,sections,point){
  const samples=18,positions=[],indices=[];
  for(let section=0;section<sections;section++){
    for(let index=0;index<samples;index++){
      const {u,thickness}=cruiserFoil(index,samples);
      const {x,y,z}=point(section,u,thickness);
      positions.push(x,y,z);
    }
  }
  for(let section=0;section<sections-1;section++)for(let index=0;index<samples;index++){
    const a=section*samples+index,b=section*samples+(index+1)%samples;
    indices.push(a,b,a+samples,b,b+samples,a+samples);
  }
  for(let i=1;i<samples-1;i++){
    const tip=(sections-1)*samples;
    indices.push(0,i+1,i,tip,tip+i,tip+i+1);
  }
  const geometry=new T.BufferGeometry();
  geometry.setAttribute('position',new T.Float32BufferAttribute(positions,3));
  geometry.setIndex(indices);
  geometry.computeVertexNormals();
  return geometry;
}
function cruiserDrive(T,group,geometry,collectPart,addBatch){
  const [diameter,halfSpacing,transom,shaftZ,axleOffset]=geometry?.length===5?geometry:cruiserSurvey.drive;
  const cast=new T.MeshStandardMaterial({color:0x1f2529,metalness:.31,roughness:.44,side:T.DoubleSide});
  const rubber=new T.MeshStandardMaterial({color:0x252727,roughness:.78});
  const steel=new T.MeshStandardMaterial({color:0x9ea8aa,metalness:.65,roughness:.29});
  const propellerMetal=new T.MeshStandardMaterial({color:0xb1b7ba,metalness:.77,roughness:.31,side:T.DoubleSide});
  const propellers=[],drives=[],tabs=[],firstFixture=group.children.length;
  const v3=(x,y,z)=>new T.Vector3(x,y,z);
  function mesh(parent,geometry,material,position){
    const item=new T.Mesh(geometry,material);
    if(position)item.position.set(...position);
    parent.add(item);return item;
  }
  function rod(parent,start,end,radius,material){
    const a=v3(...start),delta=v3(...end).sub(a);
    const item=mesh(parent,new T.CylinderGeometry(radius,radius,delta.length(),12),material);
    item.position.copy(a).addScaledVector(delta,.5);
    item.quaternion.setFromUnitVectors(v3(0,1,0),delta.normalize());
    return item;
  }
  const hubGeometry=new T.LatheGeometry(
    [[-.066,.023],[-.052,.039],[.040,.046],[.054,.026]].map(([x,r])=>new T.Vector2(r,x)),18);
  // Adjustable propeller planes straddle the single effective disk used by
  // TwinSterndrive. The leading and trailing propellers counter-rotate.
  const bladeGeometries=[1,-1].map(hand=>foilLoft(T,17,(row,u,t)=>cruiserBlade(row,16,u,t,diameter,hand)));
  for(const [side,name] of [[1,'Port'],[-1,'Starboard']]){
    const y=side*halfSpacing;
    mesh(group,new T.BoxGeometry(.15,.30,.43),cast,[transom+.015,y,-.085]);
    rod(group,[transom-.073,y,-.166],[transom+.006,y,-.166],.116,rubber);
    for(const dx of [-.066,-.045,-.024]){
      const rib=mesh(group,new T.TorusGeometry(.107,.009,6,16),rubber,[transom+dx,y,-.166]);
      rib.rotation.y=Math.PI/2;
    }
    for(const dy of [-.113,.113])for(const z of [-.234,.075]){
      const fastener=mesh(group,new T.CylinderGeometry(.016,.016,.021,6),steel,[transom-.068,y+dy,z]);
      fastener.rotation.z=Math.PI/2;
    }
    const hinge=new T.Group();
    hinge.name=name+' trim tab';hinge.position.set(transom,.97*side,-.12);
    hinge.rotation.x=side*T.MathUtils.degToRad(21);group.add(hinge);tabs.push(hinge);
    mesh(hinge,new T.BoxGeometry(.28,.375,.012),steel,[-.14,0,0]);
    const drive=new T.Group();drive.name=name+' sterndrive';drive.position.set(transom,y,shaftZ);
    drive.userData.physicsJoint={axis:[0,0,1],label:name+' sterndrive steering axis'};
    group.add(drive);drives.push(drive);

    mesh(drive,foilLoft(T,strut.length,(row,u,t)=>cruiserLeg(u,t,axleOffset,...strut[row])),cast);
    mesh(drive,new T.BoxGeometry(.414,.312,.025),cast,[-axleOffset+.080,0,.252]);
    mesh(drive,new T.BoxGeometry(.306,.241,.020),cast,[-axleOffset+.094,0,.445]);
    rod(drive,[-axleOffset-.071,0,0],[-axleOffset+.139,0,0],.042,cast);
    for(const sign of [-1,1]){
      rod(drive,[-.017,sign*.135,.565],[-axleOffset+.122,sign*.105,.428],.017,steel);
      rod(drive,[-axleOffset+.160,sign*.114,.454],[-.011,sign*.138,.575],.031,cast);
    }
    const disk=new T.Group();
    disk.name=name+' propeller disk';disk.position.set(-axleOffset,0,0);drive.add(disk);
    for(const [index,direction] of [[0,1],[1,-1]]){
      const rotor=new T.Group();
      rotor.name=name+(index?' aft propeller':' forward propeller');
      rotor.position.x=index?-.047:.037;
      rotor.scale.setScalar(index?.91:1);
      if(index)rotor.rotation.x=Math.PI/3;
      rotor.userData.physicsJoint={axis:[1,0,0],label:rotor.name};
      disk.add(rotor);propellers.push({rotor,direction,index:side===1?0:1});
      const hub=mesh(rotor,hubGeometry,propellerMetal);hub.rotation.z=-Math.PI/2;
      for(let i=0;i<3;i++){
        mesh(rotor,bladeGeometries[index],propellerMetal).rotation.x=2*Math.PI*i/3;
      }
    }
  }
  // Keep each drive pivot and propeller shaft independent while batching
  // their rigid fittings for repeated fleet views.
  const discarded=new Set();
  function batchFixtures(parent,fixtures){
    const materials=new Map();
    for(const item of fixtures.filter(child=>child.isMesh)){
      item.updateMatrix();
      collectPart(item.geometry.clone(),0xffffff,item.matrix,item.material,materials);
      discarded.add(item.geometry);item.removeFromParent();
    }
    for(const [material,batch] of materials)showInLowWaterCapture(addBatch(parent,material,batch));
  }
  batchFixtures(group,group.children.slice(firstFixture));
  for(const drive of drives)batchFixtures(drive,drive.children);
  for(const {rotor} of propellers)batchFixtures(rotor,rotor.children);
  for(const geometry of discarded)geometry.dispose();
  return {propellers,drives,tabs};
}

function portHoist(T,hull,{fittings,collectPart,addBatch,metal,steel}){
  const {box,rod}=fittings(),alloy=0xb3bdbf,paint=0x48565c,rubber=0x293130,lineColor=0x75878b;
  // A bolted socket and an exterior doubler share the port gunwale frame.
  box(liftX,hingeY,.817,.23,.195,.034,paint);
  box(liftX,1.271,.68,.19,.032,.26,paint,new T.Euler(-.055,0,0));
  for(const dx of [-.075,.075]){
    for(const dy of [-.06,.06])rod([liftX+dx,hingeY+dy,.831],[liftX+dx,hingeY+dy,.846],.012,steel);
    for(const z of [.59,.76])rod([liftX+dx,1.264,z],[liftX+dx,1.293,z],.012,steel);
  }
  rod([liftX,hingeY,.831],[liftX,hingeY,1.84],.051,alloy);
  for(const z of [.864,1.45,1.80])rod([liftX,hingeY,z],[liftX,hingeY,z+.034],.069,paint);
  // Two padded crossbearers span the engine hatch on four cockpit sole feet.
  for(const x of [liftX-.265,liftX+.215]){
    box(x,.0175,.611,.065,.905,.032,alloy);
    box(x,.13,.6335,.060,.325,.013,rubber);
    for(const y of [-.408,.443]){
      box(x,y,.565,.09,.065,.06,paint);
      box(x,y,.541,.11,.085,.012,alloy);
    }
  }
  const jib=new T.Group(),bins=new Map();
  jib.name='Slewing davit jib';jib.position.set(liftX,hingeY,0);hull.add(jib);
  const ax=new T.Vector3(0,1,0);
  function part(geometry,color,pos,q){
    const matrix=new T.Matrix4().compose(new T.Vector3(...pos),q??new T.Quaternion(),new T.Vector3(1,1,1));
    collectPart(geometry,color,matrix,metal,bins);
  }
  function tube(from,to,width,depth,color){
    const a=new T.Vector3(...from),b=new T.Vector3(...to),delta=b.clone().sub(a);
    part(new T.BoxGeometry(width,delta.length(),depth),color,a.lerp(b,.5).toArray(),
      new T.Quaternion().setFromUnitVectors(ax,delta.normalize()));
  }
  function wheel(x,y,z,r,length,color){
    part(new T.CylinderGeometry(r,r,length,20),color,[x,y,z],new T.Quaternion().setFromAxisAngle(new T.Vector3(0,0,1),Math.PI/2));
  }
  tube([0,0,1.84],[0,davitReach,tipZ],.073,.09,alloy);
  tube([0,0,1.48],[0,.64,2.01],.055,.060,paint);
  for(const x of [-.044,.044])tube([x,.97,2.075],[x,1.075,2.135],.018,.10,paint);
  wheel(0,davitReach,tipZ,.055,.062,paint);wheel(.053,davitReach,tipZ,.014,.022,steel);
  // The line winds onto a transverse drum and passes up the jib to the head sheave.
  for(const x of [-.066,.066])tube([x,-.035,1.48],[x,-.035,1.65],.018,.10,paint);
  wheel(0,-.04,1.615,.056,.12,paint);
  for(let i=-4;i<=4;i++)wheel(.011*i,-.04,1.615,.059,.011,lineColor);
  for(const x of [-.065,.065])wheel(x,-.04,1.615,.071,.014,alloy);
  tube([.072,-.04,1.615],[.072,-.12,1.565],.013,.014,paint);
  wheel(.10,-.12,1.565,.012,.057,rubber);
  tube([0,-.07,1.657],[0,-.035,1.88],.006,.006,lineColor);
  tube([0,-.035,1.88],[0,1.038,2.171],.006,.006,lineColor);
  for(const [mat,batch] of bins)showInLowWaterCapture(addBatch(jib,mat,batch));

  const ropeMat=new T.MeshStandardMaterial({color:lineColor,roughness:.6,metalness:.2});
  const segments=8,line=new T.InstancedMesh(new T.CylinderGeometry(.0045,.0045,1,6),ropeMat,segments);
  line.name='Davit winch line';line.frustumCulled=false;hull.add(showInLowWaterCapture(line));
  // The electromagnet face is the solver attachment point, with the cable
  // entering the potted coil through its insulated gland on top.
  const magnet=new T.Group();magnet.name='Davit electromagnet';hull.add(magnet);
  const bright=new T.MeshStandardMaterial({color:0xaab7b6,roughness:.38,metalness:.5});
  const coil=new T.MeshStandardMaterial({color:0x39484f,roughness:.62,metalness:.25});
  function disc(name,radius,height,z,material){
    const mesh=new T.Mesh(new T.CylinderGeometry(radius,radius,height,20),material);
    mesh.name=name;mesh.rotation.x=Math.PI/2;mesh.position.z=z;magnet.add(mesh);
  }
  disc('Magnet landing face',.0335,.003,.0015,bright);
  disc('Potted magnet winding',.034,.028,.017,coil);
  disc('Magnet cover',.029,.004,.033,bright);
  disc('Cable strain relief',.007,.014,.042,coil);
  const magnetLight=new T.MeshStandardMaterial({color:0x27312b,emissive:0x37c565,emissiveIntensity:0});
  disc('Magnet energized indicator',.006,.002,.036,magnetLight);magnet.children.at(-1).position.x=.016;
  // Folding hook keeper stands on the forward saddle when the empty cable is parked.
  const keeper=new T.Group();keeper.name='Folding magnet keeper';
  const parked=liftMechanism(1);
  keeper.position.set(liftX+.215,parked.padY,.645);
  const socket=new T.Vector3(-.215,0,parked.padZ+bridleHeight-.645);
  const stalk=new T.Mesh(new T.CylinderGeometry(.006,.009,socket.length(),7),bright);
  stalk.position.copy(socket).multiplyScalar(.5);
  stalk.quaternion.setFromUnitVectors(ax,socket.clone().normalize());
  const clip=new T.Mesh(new T.CylinderGeometry(.030,.02,.005,12),bright);
  clip.rotation.x=Math.PI/2;clip.position.copy(socket);clip.position.z-=.0025;
  keeper.add(stalk,clip);hull.add(keeper);
  const tip=new T.Vector3(),load=new T.Vector3(),bulge=new T.Vector3(),v=new T.Vector3(),a=new T.Vector3(),b=new T.Vector3();
  const section=new T.Object3D(),inverse=new T.Quaternion(),origin=new T.Vector3(),frame=new T.Euler(0,0,0,'ZYX');
  const localUp=new T.Vector3(),cableEnd=new T.Vector3(),upAxis=new T.Vector3(0,0,1);
  function setLift(level,cable,carrier,occupied=false,riderPose,goal=level){
    const m=liftMechanism(level);jib.rotation.z=m.slew;hull.userData.portLiftLevel=level;
    let paid=m.paid;
    if(cable?.length===8&&carrier){
      inverse.setFromEuler(frame.set(carrier.heel,carrier.pitch,carrier.yaw,'ZYX')).invert();
      origin.set(carrier.x,carrier.y,carrier.z);
      tip.fromArray(cable).sub(origin).applyQuaternion(inverse);
      load.fromArray(cable,3).sub(origin).applyQuaternion(inverse);paid=cable[6];
      if(riderPose?.length===15)localUp.fromArray(riderPose,9).applyQuaternion(inverse).normalize();
      else localUp.copy(upAxis);
    }else{
      localUp.copy(upAxis);tip.set(m.padX,m.padY,tipZ);load.set(m.padX,m.padY,m.padZ+bridleHeight);
    }
    keeper.visible=!occupied&&level>.995&&Math.hypot(load.x-parked.padX,load.y-parked.padY,load.z-parked.padZ-bridleHeight)<.04;
    magnetLight.emissiveIntensity=occupied&&(level<.99999||goal===0)?1.2:0;
    magnet.position.copy(load);magnet.quaternion.setFromUnitVectors(upAxis,localUp);
    cableEnd.copy(load).addScaledVector(localUp,.049);a.copy(tip);
    const chord=tip.distanceTo(load),sag=Math.min(.16,Math.sqrt(Math.max(0,paid-chord)*Math.max(.02,chord)*.375));
    // Sag perpendicular to a sloped span; a nearly vertical slack fall bows
    // away from the hull. A taut span reduces to exactly its two endpoints.
    v.copy(load).sub(tip).normalize();bulge.set(0,0,-1).addScaledVector(v,v.z);
    if(bulge.lengthSq()<.01)bulge.set(0,1,0);
    bulge.normalize().multiplyScalar(sag);
    for(let i=0;i<segments;i++){
      const f=(i+1)/segments;b.lerpVectors(tip,cableEnd,f).addScaledVector(bulge,4*f*(1-f));
      section.position.copy(a).lerp(b,.5);v.subVectors(b,a);section.scale.set(1,v.length(),1);
      section.quaternion.setFromUnitVectors(ax,v.normalize());section.updateMatrix();
      line.setMatrixAt(i,section.matrix);a.copy(b);
    }
    line.instanceMatrix.needsUpdate=true;
  }
  setLift(1);return setLift;
}

export function cabinCruiser(T,sonarCanvas,chartCanvas,driveGeometry,interior=vehicleShell(cruiserModel)){
  // Keep local light counts fixed so toggle changes are uniform updates.
  // Remote cruisers add lights only when they actually illuminate the scene.
  const fixedLightCount=Boolean(sonarCanvas);
  function switchFixture(fixture,on){
    fixture.userData.ratedIntensity??=fixture.intensity;
    fixture.visible=fixedLightCount||on;
    fixture.intensity=on?fixture.userData.ratedIntensity:0;
  }
  const group=new T.Group();group.name='Sea Ray Sundancer 320';group.rotation.order='ZYX';
  const trim=0x253b40,steel=0xb8c9c8;
  const solid=new T.MeshStandardMaterial({vertexColors:true,side:T.DoubleSide,roughness:.62}),
    metal=new T.MeshStandardMaterial({vertexColors:true,side:T.DoubleSide,roughness:.33,metalness:.35});
  let sky;
  deckReflection(metal,()=>sky);deckReflection(solid,()=>sky);
  function reflectGlass(glazing,hullWindow){
    glazing.customProgramCacheKey=()=>sky?(hullWindow?'cruiser-acrylic':'cruiser-glass-sky'):'cruiser-glass';
    glazing.onBeforeCompile=shader=>bindCruiserGlass(shader,sky,hullWindow);
  }
  // Use warm reflected light under the valances instead of exposing the
  // cabin metalwork directly to the open sea reflection.
  function cabinReflection(finish){
    finish.customProgramCacheKey=()=>'sundancer-interior';
    finish.onBeforeCompile=bindCruiserCabin;
  }
  function setSkyReflection(uniform){sky=uniform;}
  const panelCentres=[-2.56,-.25,2.10,-2.56,-.25,2.10];
  const damage=panelCentres.map(x=>({
    condition:{value:100},radius:{value:0},centre:{value:new T.Vector2(x,-.30)},
  }));
  function hullFinish({condition,radius,centre},index,source){
    const material=new T.MeshPhysicalMaterial({vertexColors:true,side:T.DoubleSide,
      roughness:.34,clearcoat:.64,clearcoatRoughness:.22});
    material.name='Hull panel '+(index+1);
    if(source){
      material.map=source.map;
      material.normalMap=source.normalMap;
      material.roughnessMap=source.roughnessMap;
    }
    material.customProgramCacheKey=()=>'cruiser-panel-'+Boolean(source)+'-'+Boolean(sky);
    material.onBeforeCompile=shader=>bindCruiserPanel(shader,sky,source,{
      panelCondition:condition,holeRadius:radius,holeCentre:centre,panelIndex:{value:index},
    });
    return material;
  }
  const panelMaterials=damage.map((state,index)=>hullFinish(state,index));
  // Dynamic fixtures share their finish and hull damage state.
  const batches=new Map(),v3=(x,y,z)=>new T.Vector3(x,y,z);
  function collectPart(geometry,color,matrix,material,collection){
    geometry.applyMatrix4(matrix);
    let batch=collection.get(material);
    if(!batch){
      batch={attributes:{position:[],normal:[],color:[]},indices:[]};
      if(material.map)batch.attributes.uv=[];
      collection.set(material,batch);
    }
    const positions=geometry.attributes.position,offset=batch.attributes.position.length/3;
    const rgb=new T.Color(color);
    for(const [name,data] of Object.entries(batch.attributes)){
      if(name==='color'){
        for(let i=0;i<positions.count;i++)data.push(rgb.r,rgb.g,rgb.b);
      }else{
        const source=geometry.attributes[name];
        for(let i=0;i<source.array.length;i++)data.push(source.array[i]);
      }
    }
    const index=geometry.index;
    for(let i=0;i<(index?.count??positions.count);i++)batch.indices.push(offset+(index?index.getX(i):i));
    geometry.dispose();
  }
  function addBatch(parent,material,batch){
    const geometry=new T.BufferGeometry();
    for(const [name,data] of Object.entries(batch.attributes))
      geometry.setAttribute(name,new T.Float32BufferAttribute(data,name==='uv'?2:3));
    geometry.setIndex(batch.indices);
    const mesh=new T.Mesh(geometry,material);
    parent.add(mesh);
    return mesh;
  }
  function fittings(frame){
    function part(geometry,color,pos,rot,scale,material=solid){
      const matrix=new T.Matrix4().compose(v3(...(pos??[0,0,0])),
        new T.Quaternion().setFromEuler(rot??new T.Euler()),v3(...(scale??[1,1,1])));
      if(frame)matrix.premultiply(frame);
      collectPart(geometry,color,matrix,material,batches);
    }
    function box(x,y,z,l,w,h,color,rotation){
      part(new T.BoxGeometry(l,w,h),color,[x,y,z],rotation);
    }
    function rod(a,b,r,color,material=metal){
      const start=v3(...a),end=v3(...b),dir=end.clone().sub(start);
      const rot=new T.Euler().setFromQuaternion(new T.Quaternion().setFromUnitVectors(v3(0,1,0),dir.clone().normalize()));
      part(new T.CylinderGeometry(r,r,dir.length(),8),color,start.lerp(end,.5).toArray(),rot,null,material);
    }
    return {part,box,rod};
  }
  const {part,box,rod}=fittings();
  // The shell cache owns the geometry and maps. Reflection uniforms and
  // damage vary per vessel, so only the material instances are local.
  const finishes=new Map();
  const node=name=>interior.getObjectByName(name);
  interior.name='Sundancer 320';
  interior.traverse(mesh=>{
    showInLowWaterCapture(mesh);
    if(!mesh.isMesh)return;
    const source=mesh.material;
    const panel=/^Panel([1-6])$/.exec(mesh.name);
    if(panel){
      const index=Number(panel[1])-1;
      mesh.material=hullFinish(damage[index],index,source);
      finishes.set(mesh.name,mesh.material);
      return;
    }
    const below=mesh.parent.name==='Interior';
    const key=source.uuid+(below?'-inside':'');
    if(!finishes.has(key)){
      const local=source.clone();
      if(source.transparent)reflectGlass(local,mesh.name==='HullWindows');
      else if(!source.emissive.getHex()){
        if(below)cabinReflection(local);
        else deckReflection(local,()=>sky);
      }
      finishes.set(key,local);
    }
    mesh.material=finishes.get(key);
  });
  group.add(interior);
  function pad(x,y,z,l,w,h,color,material=solid){
    part(new T.SphereGeometry(1,16,10),color,[x,y,z],null,[l,w,h],material);
  }
  // Flood surfaces and sensor mounts follow the collision hull stations.
  const stations=hullSections.flatMap(([x],index)=>{
    if(index===hullSections.length-1)return [x];
    const next=hullSections[index+1][0],segments=Math.ceil((next-x)/spacing);
    return Array.from({length:segments},(_,i)=>interpolate(x,next,i/segments));
  });
  const sections=stations.map(hullSection);
  const [sonarX,sonarY,sonarZ]=sonarMount;
  const [, , , sonarKeel]=hullSection(sonarX);
  rod([sonarX,sonarY,sonarKeel+.02],[sonarX-.04,sonarY,sonarZ+.024],.058,trim);
  pad(sonarX-.06,sonarY,sonarZ+.029,.17,.095,.047,trim);

  const setLift=portHoist(T,group,{fittings,collectPart,addBatch,metal,steel});
  const {propellers,drives,tabs}=cruiserDrive(T,group,driveGeometry,collectPart,addBatch);
  const fixed=(geometry,color,parent=group,basic=false)=>{
    const material=basic?new T.MeshBasicMaterial({color}):new T.MeshStandardMaterial({color,roughness:.44});
    const m=new T.Mesh(geometry,material);parent.add(m);return m;
  };
  const steeringWheel=node('Steering_wheel_pivot');
  const throttleLevers=['port','starboard'].map(side=>node('Throttle_'+side+'_pivot'));
  const wheelAxis=v3(-.981625,.190822,0).normalize();
  function setHelmControls(portThrottle,rudderAngle,starboardThrottle=portThrottle){
    const {wheel,port,starboard}=cruiserHelm(rudderAngle,portThrottle,starboardThrottle);
    throttleLevers[0].rotation.z=port;
    throttleLevers[1].rotation.z=starboard;
    steeringWheel.quaternion.setFromAxisAngle(wheelAxis,wheel);
  }
  setHelmControls(0,0);
  const cabin=new T.Group();cabin.name='Forward cabin';group.add(cabin);
  const cabinObjects=new Map();
  let electricalPower=true;
  function cabinPart(g,color,position,parent=cabin,basic=false){
    const piece=fixed(g,color,parent,basic);
    piece.position.set(...position);return piece;
  }
  const deckObjects=new Map(),helmIndicators=new Map(),wiperPivots=[];
  deckObjects.set('cabin',node('Companionway'));
  for(const [i,id] of ['search','underwater','wipers','anchor','bilge'].entries()){
    const mount=new T.Group();
    mount.name=id+' switch';mount.position.set(-.034,-.448+i*.074,1.272);group.add(mount);
    cabinPart(new T.BoxGeometry(.020,.066,.061),0x293d40,[0,0,0],mount);
    const rocker=cabinPart(new T.BoxGeometry(.016,.043,.038),id==='bilge'?0x8a4631:0x5b6765,[-.014,0,0],mount);
    const light=cabinPart(new T.BoxGeometry(.009,.022,.009),0x61726a,[-.024,0,.012],mount);
    if(id==='bilge'&&sonarCanvas){
      const labelCanvas=document.createElement('canvas');labelCanvas.width=128;labelCanvas.height=36;
      const ctx=labelCanvas.getContext('2d');
      ctx.fillStyle='#253230';ctx.fillRect(0,0,128,36);
      ctx.font='bold 27px sans-serif';ctx.textAlign='center';ctx.textBaseline='middle';
      ctx.fillStyle='#f1ede0';ctx.fillText('BILGE',64,20);
      const labelTexture=new T.CanvasTexture(labelCanvas);labelTexture.colorSpace=T.SRGBColorSpace;
      const label=cabinPart(new T.PlaneGeometry(.062,.018),0xffffff,[-.022,0,-.042],mount);
      label.material.map=labelTexture;
      label.rotation.set(Math.PI/2,0,-Math.PI/2,'ZXY');
    }
    helmIndicators.set(id,{rocker,light});deckObjects.set(id,mount);
  }
  function setHelmSwitch(id,on){
    const {rocker,light}=helmIndicators.get(id);
    rocker.rotation.y=on?.23:-.23;
    light.material.emissive.setHex(on&&electricalPower?0x44e7a9:0);
    light.material.emissiveIntensity=on&&electricalPower?.85:0;
  }
  const gate=node('Walkthrough');
  deckObjects.set('windshield',gate);
  gate.add(node('PortWiper'));
  for(const marker of [node('StarboardWiper'),node('PortWiper')]){
    const mount=new T.Group();
    mount.rotation.x=-Math.PI/2;
    marker.add(mount);
    cabinPart(new T.CylinderGeometry(.031,.031,.025,14),trim,[0,0,0],mount).rotation.x=Math.PI/2;
    const pivot=new T.Group();pivot.name='Windshield wiper';mount.add(pivot);wiperPivots.push(pivot);
    cabinPart(new T.BoxGeometry(.012,.24,.015),trim,[0,.122,.014],pivot);
    cabinPart(new T.BoxGeometry(.020,.31,.015),0x121416,[.018,.287,.005],pivot);
  }
  function setWiper(angle){for(const pivot of wiperPivots)pivot.rotation.z=angle-.68;}
  setWiper(0);
  let opening=false;
  function toggleWindshield(){opening=!opening;}
  function slideWindshield(dt){
    // Local -Z in glTF is port in the simulation.
    gate.position.z=T.MathUtils.damp(gate.position.z,opening?.685:0,9,dt);
  }
  const setAnchor=boatAnchorView(T,group);
  // Intersect the rendered plating triangles so fittings and joinery follow
  // both the narrowing bow in plan and the V of the lower hull in section.
  const platingBands=cruiserSurvey.plating.slice(1).filter(([f])=>f>=0);
  const plating=sections.map(section=>platingBands.map(([f,t])=>
    v3(...xyz(cruiserVertex(...section,bowX,1,f,t)))));
  const mouldRay=new T.Ray(v3(0,2,0),v3(0,-1,0)),mouldHit=v3(0,0,0);
  function hullHalfBeam(x,z){
    mouldRay.origin.set(x,2,z);
    for(let i=1;i<plating.length;i++){
      const aft=plating[i-1],forward=plating[i];
      if(x<aft.at(-1).x||x>forward[0].x)continue;
      for(let j=1;j<aft.length;j++){
        if(mouldRay.intersectTriangle(aft[j-1],forward[j-1],aft[j],false,mouldHit)||
           mouldRay.intersectTriangle(aft[j],forward[j-1],forward[j],false,mouldHit))return mouldHit.y;
      }
    }
    return 0;
  }
  const cabinAft=1.19,cabinFore=3.68,cabinSole=.23,cabinInset=.052;
  const cabinRoof=x=>Math.min(1.064,.963+.118*(x-cabinAft));
  const innerBeam=(x,z)=>hullHalfBeam(x,z)-cabinInset;
  const media=node('Screen');
  const display=cabinPart(new T.BoxGeometry(.006,.022,.004),0x4a5457,[3.471,0,.686]);
  cabinObjects.set('radio',media);
  const dome=new T.Group();dome.name='Cabin lamp';dome.position.set(1.972,.065,cabinRoof(1.972)-.02);cabin.add(dome);
  const bezelCabin=cabinPart(new T.CylinderGeometry(.12,.126,.032,32),0x9d8e71,[0,0,0],dome);
  bezelCabin.rotation.x=Math.PI/2;
  const filament=cabinPart(new T.SphereGeometry(1,24,12),0xbdb69d,[0,0,-.022],dome);
  filament.scale.set(.106,.106,.040);
  const cabinLamp=new T.PointLight(0xffdfbc,1.9,2.6,2);
  cabinLamp.name='Cabin lamp emitter';cabinLamp.position.copy(dome.position);cabinLamp.position.z-=.14;
  switchFixture(cabinLamp,false);cabin.add(cabinLamp);
  cabinObjects.set('light',dome);
  function setCabinLight(on){
    on=on&&electricalPower;
    switchFixture(cabinLamp,on);filament.material.emissive.setHex(on?0xffc77a:0);filament.material.emissiveIntensity=on?.8:0;
  }
  function setRadio(on){display.material.emissive.setHex(on&&electricalPower?0x6dcc91:0);}
  // In the accelerating hull frame gravity and inertia drive flow along
  // both axes. The Modelica reservoirs own all boarding and discharge.
  const localUp=new T.Vector3(),inversePose=new T.Quaternion();
  let lastPoolTime,previousSpeed,previousSway,forward=0,starboard=0,slopeX=0,slopeY=0;
  function poolForcing(time,speed=0,drives){
    const sway=drives?.[7]??0;
    localUp.set(0,0,1).applyQuaternion(inversePose.copy(group.quaternion).invert());
    const frame=floodForcing(localUp.x,localUp.y,localUp.z,speed,drives?.[0]??1,sway,drives?.[8]??0,
      time-(lastPoolTime??time),previousSpeed??0,previousSway??0);
    ({slopeX,slopeY,forward,starboard}=frame);
    lastPoolTime=time;previousSpeed=frame.surge;previousSway=sway;
  }
  function pool(name,nx,ny,aft,fore,beam,floor,width,roof){
    const slosh=compartmentWater(nx+1,ny+1,fore-aft,2*beam);
    const g=new T.PlaneGeometry(1,1,nx,ny);
    const water=cabinPart(g,0x4c9ba6,[0,0,0],group);
    water.name=name;water.frustumCulled=false;water.visible=false;
    Object.assign(water.material,{side:T.DoubleSide,transparent:true,roughness:.15,depthWrite:false});
    // Ripples below the mesh spacing disturb the reflection where the
    // resolved flow is moving. Calm water keeps its unperturbed normal.
    const clock={value:0};
    water.material.onBeforeCompile=shader=>bindCruiserPool(shader,clock);
    const points=g.attributes.position,fill=new T.BufferAttribute(new Float32Array(points.count),1);
    const motion=new T.BufferAttribute(new Float32Array(points.count),1);
    g.setAttribute('poolDepth',fill);g.setAttribute('poolSpeed',motion);
    const widths=new Float64Array(nx+1);
    function update(depth,time){
      if(depth>0){
        for(let i=0;i<=nx;i++){
          const x=interpolate(aft,fore,i/nx);
          widths[i]=width(x,Math.min(roof(x),floor+depth));
          for(let j=0;j<=ny;j++){
            slosh.level[j*(nx+1)+i]=floodDatum(x,aft,fore,widths[i],j,ny,slopeX,slopeY).level;
          }
        }
      }
      const depths=slosh.update(time,Math.max(0,depth),forward,starboard);
      const surface=floodCover(depth);
      water.visible=Boolean(surface.visible);
      if(!water.visible)return;
      clock.value=time;
      water.material.opacity=surface.opacity;
      for(let i=0;i<=nx;i++){
        const x=interpolate(aft,fore,i/nx),limit=roof(x);
        for(let j=0;j<=ny;j++){
          const k=j*(nx+1)+i;
          const liner=width(x,Math.min(limit,floor+depths[k]));
          const vertex=floodVertex(j,ny,liner,widths[i],floor,depths[k],slopeY,limit,slosh.u[k],slosh.v[k]);
          points.setXYZ(k,x,vertex.y,vertex.z);
          motion.setX(k,vertex.speed);
          fill.setX(k,vertex.fill);
        }
      }
      points.needsUpdate=true;fill.needsUpdate=true;motion.needsUpdate=true;g.computeVertexNormals();
    }
    function surfaceAt(x,y){
      const i=T.MathUtils.clamp((x-aft)/(fore-aft)*nx,0,nx);
      const ix=Math.min(nx-1,Math.floor(i));
      const halfWidth=interpolate(widths[ix],widths[ix+1],i-ix)||beam;
      const j=T.MathUtils.clamp((1-y/halfWidth)*.5*ny,0,ny);
      const iy=Math.min(ny-1,Math.floor(j));
      const k=iy*(nx+1)+ix,d=slosh.depth;
      return floor+interpolate(interpolate(d[k],d[k+1],i-ix),interpolate(d[k+nx+1],d[k+nx+2],i-ix),j-iy);
    }
    return {update,surfaceAt};
  }
  const cabinPool=pool('Cabin flood surface',32,32,cabinAft,cabinFore,1.25,cabinSole,
    (x,z)=>Math.max(0,innerBeam(x,z)-.01),cabinRoof);
  const cockpitPool=pool('Cockpit flood surface',64,32,-3.59,1.16,1.085,.535,()=>1.085,()=>Infinity);
  const bowPool=pool('Bow lounge flood surface',32,24,2.72,4.69,.76,1.09,x=>.71*hullSection(x)[1],()=>Infinity);
  const runnel=cabinPart(new T.PlaneGeometry(1,1,16,8),0xade4e8,[0,0,0],group);
  runnel.name='Companionway inflow';runnel.frustumCulled=false;runnel.visible=false;
  Object.assign(runnel.material,{side:T.DoubleSide,transparent:true,opacity:.66,roughness:.14,depthWrite:false});
  let cabinWaterLevel=-.65;
  function setPools(level,bowDepth,deckDepth,flow,time){
    cabinWaterLevel=level;
    cabinPool.update(level-cabinSole,time);
    cockpitPool.update(deckDepth,time);
    bowPool.update(bowDepth,time);
    // Show the flow over the two steps even while the bilge below the
    // cabin sole is still filling. A breached hull has its own jets.
    const sample=(u,v)=>floodRunnel(flow,level,deckDepth,cabinSole,time,u,v);
    runnel.visible=Boolean(sample(0,0).visible);
    if(!runnel.visible)return;
    const points=runnel.geometry.attributes.position;
    for(let i=0;i<=16;i++){
      for(let j=0;j<=8;j++){
        const p=sample(i/16,j/4-1);
        points.setXYZ(j*17+i,p.x,p.y,p.z);
      }
    }
    points.needsUpdate=true;runnel.geometry.computeVertexNormals();
  }
  // Intersect each bilge surface with the loft. At low fill, even the
  // centreline can be dry at the ends of a compartment.
  const bilgeSegments=32;
  function fitBilge(level,z,sign){
    const g=level.geometry,position=g.attributes.position,row=bilgeSegments+1;
    let first=row,last=-1;
    for(let j=0;j<row;j++){
      const dx=2.18*(j/bilgeSegments-.5);
      const x=level.position.x+dx,centre=z+dx*slopeX;
      if(hullHalfBeam(x,centre)<=.025)continue;
      // Find where the inclined surface intersects this side of the V.
      let beam=0,outer=.93;
      for(let n=0;n<10;n++){
        const y=(beam+outer)*.5;
        if(y<hullHalfBeam(x,centre+sign*y*slopeY)-.025)beam=y;
        else outer=y;
      }
      first=Math.min(first,j);last=j;
      position.setXYZ(sign>0?j:j+row,dx,sign*beam,dx*slopeX+sign*beam*slopeY);
      position.setXYZ(sign>0?j+row:j,dx,0,dx*slopeX);
    }
    g.setDrawRange(last>first?6*first:0,6*Math.max(0,last-first));
    position.needsUpdate=true;
    g.computeVertexNormals();
    level.position.z=z;
  }
  const floodingEffects=panelCentres.map((x,index)=>{
    const sign=index<3?1:-1,particles=new Float32Array(60*3),geometry=new T.BufferGeometry();
    geometry.setAttribute('position',new T.BufferAttribute(particles,3).setUsage(T.DynamicDrawUsage));
    const spray=new T.Points(geometry,new T.PointsMaterial({color:0x8ad4e7,size:.061,transparent:true,
      opacity:.72,depthWrite:false}));
    spray.name='Flood inflow '+(index+1);spray.frustumCulled=false;spray.visible=false;group.add(spray);
    const level=cabinPart(new T.PlaneGeometry(2.18,.94,bilgeSegments,1),0x4d9eac,[x,0,0],group);
    level.name='Bilge water '+(index+1);
    level.frustumCulled=false;
    level.material.transparent=true;level.material.opacity=.58;level.material.depthWrite=false;level.visible=false;
    return {sign,spray,level};
  });
  function updateDamage(health,flood,panels,time,bowDepth=0,deckDepth=0,intoCabin,speed,drives){
    poolForcing(time,speed,drives);
    setPools(.5*(flood[13]+flood[28]),bowDepth,deckDepth,intoCabin?intoCabin[0]+intoCabin[1]:0,time);
    for(let i=0;i<floodingEffects.length;i++){
      const {sign,spray,level}=floodingEffects[i],rate=flood[5*i+1],o=3*i;
      const panel=damage[i],holeArea=flood[5*i+2],z=flood[5*i+3];
      const breach=cruiserBreach(holeArea,rate,flood[5*i],z,Number(i%3===2),cabinSole,cabinWaterLevel,cabinRoof(cabinFore));
      panel.condition.value=health[i];
      panel.radius.value=breach.radius;
      if(holeArea>0&&sign*panels[o+1]>0)panel.centre.value.set(panels[o],panels[o+2]);
      level.visible=Boolean(breach.bilge);
      if(level.visible)fitBilge(level,z,sign);
      spray.visible=Boolean(breach.jet);
      if(!spray.visible)continue;
      const {x:originX,y:originZ}=panel.centre.value;
      const [,w,top,keel]=hullSection(originX);
      const {width}=cruiserSection(originX,originZ,w,top,keel,bowX);
      const position=spray.geometry.attributes.position;
      for(let k=0;k<position.count;k++){
        const drop=cruiserInflow(k,position.count,time,rate,sign,originX,originZ,width);
        position.setXYZ(k,drop.x,drop.y,drop.z);
      }
      position.needsUpdate=true;
      spray.material.opacity=breach.opacity;
    }
  }
  // Round, flush-mounted downlights. The lens face, opaque-scene light and
  // optical scattering use the same position and boat-frame negative Z axis.
  const bezel=new T.CylinderGeometry(.081,.081,.025,16);bezel.rotateX(Math.PI/2);
  const disk=new T.CircleGeometry(.063,16);disk.rotateY(Math.PI);
  const emitters=new T.InstancedMesh(disk,new T.MeshBasicMaterial({color:0xffd38a}),hullLamps.length);
  emitters.name='Underwater downlight lenses';emitters.visible=false;group.add(emitters);
  const underwaterLamps=hullLamps.map(({x,y,z,panel,flood,intensity,range_m},i)=>{
    part(bezel.clone(),steel,[x,y,z+.015],null,null,panelMaterials[panel]);
    emitters.setMatrixAt(i,new T.Matrix4().makeTranslation(x,y,z));
    const led=new T.SpotLight(0xffc476,intensity,range_m,.91,.89,1.25);
    led.name='Hull downlight '+(i+1);switchFixture(led,false);
    led.userData.scatterGain=.24;led.userData.diffuseHullOnly=!flood;
    if(!flood)led.layers.set(31); // Overlapping hull glow carries these fixtures in the water.
    led.position.set(x,y,z-.002);led.target.position.set(x,y,z-1.002);
    group.add(led,led.target);return led;
  });
  bezel.dispose();
  // Bake each housing into the existing hull batches. Keep its glass just
  // behind the feed origin so the sensor can see out across its whole field.
  for(const [id,[position,target]] of Object.entries(cruiserUnderwaterViews)){
    const lensCentre=v3(...position),axis=v3(...target).sub(lensCentre).normalize();
    const behind=distance=>lensCentre.clone().addScaledVector(axis,-distance).toArray();
    if(id==='motorBow'){
      // Recess the rear of the port in the rising forefoot. Only the bezel
      // and the tapered nose protrude below the plating.
      const aft=v3(...behind(.12)),front=v3(...behind(.022));
      const shell=new T.CylinderGeometry(.037,.054,aft.distanceTo(front),16);
      shell.applyQuaternion(new T.Quaternion().setFromUnitVectors(v3(0,1,0),axis));
      part(shell,trim,aft.lerp(front,.5).toArray(),null,null,metal);
      rod(behind(.025),behind(.006),.038,steel);
      rod(behind(.006),behind(.003),.031,0x234450);
      continue;
    }
    // The side camera mounts are part of the two midship hull plates.
    const cameraMaterial=id==='motorPort'?panelMaterials[1]:
      id==='motorStarboard'?panelMaterials[4]:metal;
    if(id!=='motorKeel' && id!=='motorStern'){
      const [x,y,z]=behind(.18);
      rod([x,y,-.16],[x,y,z],.041,steel,cameraMaterial);
    }
    rod(behind(.23),behind(.022),.067,trim,cameraMaterial);
    rod(behind(.025),behind(.006),.069,steel,cameraMaterial);
    rod(behind(.006),behind(.003),.052,0x234450,cameraMaterial);
  }
  const swivel=new T.Group();swivel.name='Roof searchlight';swivel.userData.physicsJoint={axis:[0,0,1],label:'Searchlight swivel'};
  node('SearchlightPivot').getWorldPosition(swivel.position);
  group.worldToLocal(swivel.position);
  group.add(swivel);
  const housing=fixed(new T.CylinderGeometry(.116,.129,.18,18),steel,swivel);
  housing.rotation.z=-Math.PI/2;
  const lens=fixed(new T.CircleGeometry(.11,20),0xfff1c6,swivel,true);
  lens.rotation.y=Math.PI/2;lens.position.x=.096;
  const light=new T.SpotLight(0xffedcd,125,48,.21,.65,1.25);light.position.set(.097,0,0);
  light.name='Roof searchlight emitter';switchFixture(light,false);lens.visible=false;
  light.target.position.set(1,0,0);swivel.add(light,light.target);
  bindSearchlightDepth(T.ShaderChunk);
  const resolution=64,depthPixels=new Uint8Array(4*resolution*resolution);
  const depthMap=new T.DataTexture(depthPixels,resolution,resolution);light.map=depthMap;light.shadow.camera.near=.055;
  const worldOrigin=new T.Vector3(),direction=new T.Vector3(),inverseBody=new T.Quaternion();
  let lastBearing,lastTilt;
  function updateSearchDepth(){
    light.updateWorldMatrix(true,false);light.target.updateWorldMatrix(true,false);
    group.getWorldQuaternion(inverseBody);light.shadow.camera.up.set(0,0,1).applyQuaternion(inverseBody);
    light.shadow.updateMatrices(light);
    if(lastBearing===swivel.rotation.z&&lastTilt===swivel.rotation.y)return;
    lastBearing=swivel.rotation.z;lastTilt=swivel.rotation.y;inverseBody.invert();
    light.getWorldPosition(worldOrigin);
    const origin=beam.material.uniforms.lensInHull.value;
    for(let y=0;y<resolution;y++)for(let x=0;x<resolution;x++){
      direction.set((2*x+1)/resolution-1,(2*y+1)/resolution-1,.5).unproject(light.shadow.camera)
        .sub(worldOrigin).normalize().applyQuaternion(inverseBody);
      let range=light.distance;
      for(const panel of decks){
        range=deckHit(origin.x,origin.y,origin.z,direction.x,direction.y,direction.z,range,...panel).distance_m;
      }
      const depth=Math.round(65535*range/light.distance),k=4*(y*resolution+x);
      depthPixels[k]=depth>>8;depthPixels[k+1]=depth&255;depthPixels[k+3]=1;
    }
    depthMap.needsUpdate=true;
  }
  const beam=new T.Mesh(new T.ConeGeometry(1,1,24,1,true),new T.ShaderMaterial({transparent:true,depthWrite:false,side:T.FrontSide,
    uniforms:{beamToHull:{value:new T.Matrix4()},lensInHull:{value:new T.Vector3()}},
    vertexShader:CruiserLightVertexStage,fragmentShader:CruiserLightFragmentStage}));swivel.add(beam);
  beam.geometry.rotateZ(Math.PI/2);beam.scale.set(15,2.6,2.6);beam.position.x=7.61;
  for(const [material,batch] of batches)showInLowWaterCapture(addBatch(group,material,batch));
  let panel,lastPanel=-Infinity;
  const panelScreens=[];
  if(sonarCanvas){
    function createDisplay(name,width,height,position,pixelWidth,pixelHeight){
      const canvas=document.createElement('canvas');canvas.width=pixelWidth;canvas.height=pixelHeight;
      const texture=new T.CanvasTexture(canvas);texture.colorSpace=T.SRGBColorSpace;
      const face=new T.Mesh(new T.PlaneGeometry(width,height),new T.MeshBasicMaterial({map:texture}));
      face.name=name;face.position.set(...position);
      face.rotation.set(Math.PI/2,0,-Math.PI/2,'ZXY');
      face.rotateX(-.28);group.add(face);panelScreens.push(face.material);
      return {ctx:canvas.getContext('2d'),texture,width:pixelWidth,height:pixelHeight};
    }
    function paintScreen(display,image,title,footer,x=0,width=display.width){
      const {ctx,height,texture}=display;
      ctx.fillStyle='#152028';ctx.fillRect(x,0,width,height);
      const contentHeight=height-49;
      const scale=Math.min((width-14)/image.width,contentHeight/image.height);
      const sourceWidth=scale*image.width,sourceHeight=scale*image.height;
      ctx.drawImage(image,x+(width-sourceWidth)/2,25+(contentHeight-sourceHeight)/2,sourceWidth,sourceHeight);
      ctx.fillStyle='#d6e8ec';ctx.font='bold 14px sans-serif';
      ctx.fillText(title,x+9,17);
      ctx.font='13px monospace';ctx.fillText(footer,x+9,height-10);
      texture.needsUpdate=true;
    }
    const chart=createDisplay('Live harbor chart',.235,.130,[-.038,-.405,1.518],320,176);
    const sonar=createDisplay('Live imaging sonar',.235,.130,[-.038,-.689,1.518],320,176);
    panel=rpm=>{
      const bearing=(450-group.rotation.z*180/Math.PI)%360;
      paintScreen(chart,chartCanvas,'HARBOR CHART','HDG '+Math.round(bearing)+'°');
      paintScreen(sonar,sonarCanvas,'3D IMAGING SONAR','0–'+sonarCanvas.dataset.range+' m   '+Math.round(Math.abs(rpm))+' RPM');
    };
  }
  beam.visible=false;
  function setElectricalPower(on){
    if(electricalPower===on)return;
    electricalPower=on;
    for(const screen of panelScreens)screen.color.setHex(on?0xffffff:0x000000);
    media.material.emissiveIntensity=on?1.25:0;
    if(on)return;
    setCabinLight(false);setRadio(false);
    emitters.visible=beam.visible=lens.visible=false;
    switchFixture(light,false);
    for(const led of underwaterLamps)switchFixture(led,false);
    for(const indicator of helmIndicators.values())indicator.light.material.emissiveIntensity=0;
  }
  function positionSearchlight(bearing,tilt){
    swivel.rotation.set(0,tilt,bearing,'ZYX');
    swivel.updateMatrix();beam.updateMatrix();
    beam.material.uniforms.beamToHull.value.multiplyMatrices(swivel.matrix,beam.matrix);
    beam.material.uniforms.lensInHull.value.copy(light.position).applyMatrix4(swivel.matrix);
  }
  async function preloadLighting(bearing,tilt,compile){
    positionSearchlight(bearing,tilt);
    updateSearchDepth();
    const meshes=[beam,lens,emitters];
    const visibility=meshes.map(mesh=>mesh.visible);
    try{
      for(const mesh of meshes)mesh.visible=true;
      await compile();
    }finally{
      meshes.forEach((mesh,index)=>{mesh.visible=visibility[index];});
    }
  }
  let previousTime,shaftRPM=0;
  function update(t,rpm,steer,settings,seaTime=t,driveState){
    if(previousTime!==undefined)slideWindshield(Math.max(0,t-previousTime));
    for(const {rotor,direction,index} of propellers){
      const pose=cruiserDrivePose(rotor.rotation.x,t-(previousTime??t),
        driveState?.[index]??rpm,direction,driveState?.[4+index]??0);
      rotor.rotation.x=pose.angle;
      drives[index].rotation.z=driveState?.[2+index]??steer;
      tabs[index].rotation.y=pose.tab;
    }
    previousTime=t;shaftRPM=rpm;
    steeringWheel.quaternion.setFromAxisAngle(wheelAxis,cruiserHelm(steer,0,0).wheel);
    if(electricalPower&&panel&&t-lastPanel>=.2){panel(rpm);lastPanel=t;}
    emitters.visible=electricalPower&&Boolean(settings[1]);
    for(const led of underwaterLamps)switchFixture(led,emitters.visible);
    positionSearchlight(settings[2],settings[3]);
    beam.visible=lens.visible=electricalPower&&Boolean(settings[0]);
    switchFixture(light,beam.visible);
    if(beam.visible)updateSearchDepth();
  }
  function dispose(){
    depthMap.dispose();
    for(const material of finishes.values())material.dispose();

    const geometries=new Set(),materials=new Set();
    group.traverse(o=>{
      if(o.userData.sharedVehicleAsset)return;
      if(o.geometry)geometries.add(o.geometry);
      if(o.material)materials.add(o.material);
    });
    for(const g of geometries)g.dispose();
    for(const m of materials){m.map?.dispose();m.dispose();}
  }
  const lamps=[{swivel,light,beam,lens,under:underwaterLamps[1]},{under:underwaterLamps[8]}];
  return {group,toggleWindshield,setSkyReflection,setLift,update,updateDamage,cabinObjects,deckObjects,setCabinLight,setRadio,setElectricalPower,setWiper,setHelmSwitch,setHelmControls,setAnchor,lamps,searchlight:{swivel,light},underwaterLamps,preloadLighting,dispose,
    cabinSurfaceAt:cabinPool.surfaceAt,get cabinWaterLevel(){return cabinWaterLevel;},get shaftRPM(){return shaftRPM;}};
}
