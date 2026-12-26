import actions from './gui-actions.json' with {type:'json'};
import {mountCrtFilter} from './crt-filter.mjs';
import {beachViews, islandViews, waterlineCameraHeight} from './harbor-cameras.mjs';
import {oceanLighting} from './ocean-lighting.mjs';
import {mountWeatherSettings} from './weather-settings.mjs';
import {loadOceanStartupWeather} from './weather-provider.mjs';
import {weatherAt} from './weather-timeline.mjs';
import {worldOrigin} from './geo-origin.mjs';
import {worldRenderPose} from './render-system.mjs';
import {mountBrowserBevyHud} from './browser-bevy-hud.mjs';
import {createBrowserViewport} from './browser-viewport.mjs';
import {frameQueue} from './frame-queue.mjs';
import {guardedFrame,showPageError} from './frame-errors.mjs';
import {planetBlend, planetDistance, planetRange} from './planet-camera.mjs';
import {planetNavigation} from './planet-navigation.mjs';
import {mountPlanetWorldMarkers} from './planet-world-markers.mjs';
import {mountPlanetViewport} from './planet-viewport.mjs';
import {cameraFlightKey,cameraSystem,modelCameraComponents} from './camera-system.mjs';
import {reflectWhaler} from './marine-finishes.mjs';
// Modified by Rumoca for ocean graphics settings.
import {duckListening} from './microduck-listening.mjs';
import {registerModelContacts} from './model-contacts.mjs';
import {addSpawnedModel,modelSpawnEffects} from './model-spawn.mjs';
import {mountActorSpawn} from './actor-spawn-panel.mjs';
import {createProfiledTask,createProfiledWorker} from './worker-profile.mjs';
import T from './vendor/three-browser.mjs';
import {preloadSundancer} from './motorboat.mjs';
import {createPlayablePolicy} from './live-policy-actor.mjs';
import {getAppliedPolicy,getAppliedDronePolicy,setAppliedPolicy,savedTrainingPolicies,rememberTrainingPolicy} from './live-training-tasks.mjs';
import {motorboatTask,whalerTask} from './vehicle-training-tasks.mjs';

import {acceptsSceneKey,actionForKey,addCameraOptions,cycleCameraOption} from './presentation-system.mjs';
import {fleetNameplates} from './fleet-nameplates.mjs';
import {offlineCatchUpSeconds,simulationProgress} from './simulation-progress.mjs';
import {renderProbe,responsivenessLog} from './responsiveness.mjs';
import {shoreBreakers} from './shore-breakers.mjs';
import {oceanProfile,oceanQuality,OceanResolution,oceanPixelRatio,harborShadows,markShadowMesh} from './ocean-graphics.mjs';
import {buildPier,pierSolids,pierPosts,landingMotion} from './ocean-pier.mjs';
import {seaReport} from './sea-state.mjs';
import {planingSpray,pontoonSpray} from './planing-spray.mjs';
import {oceanSurface} from './ocean-surface.mjs';
import {WaterReflectionBudget,waterReflectionTiers} from './water-reflection-budget.mjs';
import {mountWorldHud,mountWorldTimeline,reportStartup as updateStartup} from './world-hud.mjs';
import {createMusicRadio} from './music-radio.mjs';
import {fixedSpawnPoints,entryPose,islandPad,committeePad,islandWalk} from './spawn-sites.mjs';
import {stationVane} from './station-vane.mjs';
import {lightStation} from './light-station.mjs';
import {surveyBoardwalk} from './island-boardwalk.mjs';
import {guardMeshes} from './boardwalk-guards.mjs';
import {boardwalkGuards,boardwalkSolids,islandSolidWire} from './island-obstacles.mjs';
import {boardwalkSurfaceFromLayout} from './microduck-ground.mjs';
import {droneSensors,placeDownCamera} from './drone-sensors.mjs';
import {liftPose,portLiftWireframes,liftMechanism,liftX,hingeY} from './stern-lift.mjs';
import {measuredPoseInCarrier,applyRiderPose} from './piccard-hoist.mjs';
import {harborWrecks,wreckSites,wreckApproach} from './red-sea-sites.mjs';
import {harborMap} from './harbor-map.mjs';
import {chartNavigation} from './harbor-map-input.mjs';
import {loadHarborCurrent,loadVehicleCurrent} from './harbor-current.mjs';
import {physicsView,sampleAirflow,sampleCurrent,currentVelocities,hullInspectionFields,refinedHullInspectionFields,cruiserInspectionFields} from './physics-view.mjs';
import {duckSlots,microduckChorale} from './microduck-chorale.mjs';
import {collisionOverlay,microduckCollisionOverlay,drawAnimalCollision,drawVesselContacts,hullWires,pontoonWires,compoundHullWires} from './collision-view.mjs';
import {readSailContact,drawSailContact,rigCapsuleValues} from './sail-contact-data.mjs';
import {cruiserInertia,inertiaOverlay,sailingInertia,subInertia} from './inertia-view.mjs';
import {surfaceCollisionShapes} from './surface-collision-view.mjs';
import {subCollisionShapes} from './sub-collision-view.mjs';
import {cruiserSonar,imagingBeepInterval} from './cruiser-sonar.mjs';
import {cruiserChart} from './cruiser-chart.mjs';
import {sailingStart,startGate,windBearing} from './sailing-start.mjs';
import {waterCaptureLayer,showInLowWaterCapture,wreckStreamlineLayer} from './render-layers.mjs';
import {wreckCaustics} from './caustics.mjs';
import {loadVehicleShell,vehicleShell} from './vehicle-assets.mjs';
import {loadInstance} from './fmi3/instance.mjs?api=3';
import {sailboatMesh,observeBoat,sailingRigFields} from './board/boat.mjs';
import {sailOutputs,readSailPanels} from './board/sail-battens.mjs';
import {bowFoamGrid,cruiserBowLength} from './bow-grid.mjs';
import {viewport as piccardPort,piccardScale} from './piccard-geometry.mjs';
import {underwaterLamp} from './sub-lamp.mjs';
import {waterCamera} from "./waterline.mjs";
import {compassReading,compassWaypoint,drawMiniCompass,drawRaceDial,raceClock,raceGroundTrack} from './compass.mjs';
import {forceDisplay,firstPersonInstruments} from './instrumentation.mjs?hud=2';
import {mastCamera} from "./mast-camera.mjs";
import {cameraCones} from './camera-cones.mjs';
import {classicBuoyFrameSize,courseScene,raceBuoyFrameSize,raceBuoyPositions,raceCourseFrame,raceCourseNotice,raceCoursePoints,raceGateEnds,raceAudio,underwaterMix,raceTargetPoint} from "./regatta.mjs";
import {courseExamples,courseInputs,courseMarkName,describeRaceCourse,formatRaceCourse,parseRaceCourse} from './race-course.mjs';
import {sha256Hex} from './vendor/sha256.mjs';
import {raceRules} from './race-rules.mjs';
import {currentLeg,foulRows,legNames,legRows,packRaceLeg,positions,racePanelView,startSequence} from './race-panel.mjs';
import {lapLeaderboard,lapClock,controlledRace,rollingFeedingScore} from "./lap-board.mjs";
import {animalSticks,controlGain,keyboardAxisKey,keyboardSticks,pilotSticks,preferredKeyboardLayout,saveKeyboardLayout} from './keyboard-sticks.mjs';
import {abyssEncounter} from './abyss-encounter.mjs';
import {abyssCaveScenery} from './abyss-cave.mjs';
import {fringingReef} from './coral-reef.mjs';
import {marineSnow,waterParticleLighting} from './marine-snow.mjs';
import {dispatchTaxis} from './rdd2-patrol.mjs';
import {waveEntries,legacyWaveEntries} from './wave-entries.mjs';
import {waterStreaks,emitReentrySpray,surfaceSpray} from './water-spray.mjs';
import {wildlifeWater} from './wildlife-wake.mjs';
import {cabinCruiser,cruiserUnderwaterViews,hullLamps,hullGlowLobes,cruiserBeamGLSL,cruiserHullGLSL} from './motorboat.mjs';
import {fishFinder} from './fish-finder.mjs';
import * as fishBodies from './fish-body.mjs';
import {baitfishMaterial} from './baitfish.mjs';
import {fishObstacles} from './fish-obstacles.mjs';
import {harborTraffic} from './harbor-traffic.mjs';
import {divePacket,gullIndex,vesselNpcNames,npcVesselLimit} from './npc-room.mjs';
import {chooseVehicle} from './fleet-menu.mjs';
import {oceanVehicles,vehicleCatalog,vehicleForRole} from './vehicle-catalog.mjs';
import {validRoomName} from './vendor/names.js';
import {namedRoomId,observeDirectory,restoreFleetHost,privateRoom,publicChannel,publicRoom,validFleetRoom} from './fleet-directory.mjs';
import {peerExpectation} from './fleet-peer-expectation.mjs';
import {optionalFleetSeat} from './fleet-seat.mjs';
import {bindFleetNetwork,fleetNetwork,fleetNetworkChanges,fleetSignaling,legacyFleetService,loadHostFleetNetwork,multiplayerUnavailable} from './fleet-network.mjs';
import {bindPlayerName} from './fleet-name.mjs';
import {bindRepositoryMenu} from "./fleet-repository-menu.mjs";
import {fleet} from "./fleet.mjs";
import {mpDebug} from "./fleet-debug.mjs";
const $=id=>document.getElementById(id);
const renderInterval=1000/60,knotsPerMetrePerSecond=3600/1852;
const objectDrawRange=5500,longSwell='1.5';
const agibotAvailable=document.body.dataset.agibotWalking==='true';
const selectableVehicles=oceanVehicles.filter(vehicle=>!vehicle.previewOnly||agibotAvailable);
const directControls=selectableVehicles.filter(vehicle=>vehicle.role!=='boat').map(vehicle=>vehicle.id);
const physicsHeadroomTargets={low:8,balanced:4,high:2};
// Present two committed world poses between worker packets. Restore the
// measured pose after drawing so mast captures and peer packets stay synchronized.
function displayPose(){
  const start=new T.Vector3(),end=new T.Vector3(),startQ=new T.Quaternion(),endQ=new T.Quaternion();
  let stamp,arrival,interval=1;
  return {
    previous:1,
    apply(mesh,time,now,running){
      if(time!==stamp){
        if(stamp===undefined){
          start.copy(mesh.position);startQ.copy(mesh.quaternion);
        }else{
          const blend=Math.min(1,(now-arrival)/interval);
          this.previous=blend;
          start.lerp(end,blend);startQ.slerp(endQ,blend);
          interval=Math.max(1,Math.min(160,Math.max(now-arrival,.9*interval)));
        }
        end.copy(mesh.position);endQ.copy(mesh.quaternion);stamp=time;arrival=now;
      }
      const blend=running?Math.min(1,(now-arrival)/interval):1;
      mesh.position.lerpVectors(start,end,blend);
      mesh.quaternion.slerpQuaternions(startQ,endQ,blend);
      return blend;
    },
    restore(mesh){mesh.position.copy(end);mesh.quaternion.copy(endQ);}
  };
}
// Blend successive completed water samples over their observed delivery time.
function waterPresentation(nominal=1){
  let stamp,arrival,interval=1;
  return {
    sample(value,now){
      if(stamp===value)return;
      interval=arrival===undefined?nominal:Math.max(nominal,Math.min(500,now-arrival));
      stamp=value;arrival=now;
    },
    blend(now,running){return running&&arrival!==undefined?Math.min(1,(now-arrival)/interval):1;}
  };
}
function pontoonPresentation(){
  const timing=waterPresentation(100);
  let stamp,from,to,shown;
  return (points,sectionTime,now,running)=>{
    if(!shown||shown.length!==points.length){
      shown=points.slice();
      from=points.slice();to=points;
      stamp=sectionTime;
      timing.sample(stamp,now);
    }else if(stamp!==sectionTime){
      // Retain the displayed trace when a new native sample arrives, so
      // a worker batch can never move the line discontinuously.
      from.set(shown);
      to=points;
      stamp=sectionTime;
      timing.sample(stamp,now);
    }
    const blend=timing.blend(now,running);
    for(let i=0;i<shown.length;i++)shown[i]=from[i]+blend*(to[i]-from[i]);
    return shown;
  };
}
function vehicleLink(url,choice){
  const link=new URL(url);
  for(const name of ['system','runtime','boat','control','demo','view'])link.searchParams.delete(name);
  const vehicle=vehicleCatalog[choice];
  if(vehicle?.launchBoat)link.searchParams.set('boat',vehicle.launchBoat);
  else if(vehicle?.world==='ocean')link.searchParams.set('control',vehicle.id);
  return link;
}
function joinRoomLink(url,room,fleet=1){
  if(fleet>1)url.searchParams.set('fleet',fleet);
  else url.searchParams.delete('fleet');
  url.searchParams.set('room',room);
  url.searchParams.set('join','1');
  return url;
}
import {hobieControllers} from './hobie-race-policies.mjs';
import {sailTrainingHelm} from './sail-training-helm.mjs';
import {modelTraining} from './model-training.mjs';
import {loadVectors} from './load-vectors.mjs';
import {firmwareMode,usualAddress} from './firmware-mode.mjs';
// The isolated copy under fw/ has loaded, so the one-shot flag its first-visit page set is spent.
if(firmwareMode(location.href).isolated)try{sessionStorage.removeItem('ocean-fw-installing');}catch{}

const resetStorage='ocean-world-reset';
const settingsFields='wind seaState sky storm quality simulationSpeed showForces diverLoadGroup compassWind compassDetails crtFilter keyLayout roomName physicsView physicsRig physicsTextLabels physicsAllLabels physicsHulls physicsWater physicsAir physicsCurrent physicsStreamlines waveLayer collisionShapes inertiaShapes cameraCones showDroneCovariance vang outhaul autoTrim showBallastMarker ballX ballY autoDeck autoJib jibTackAssist mainCar jibCar jibSheet searchLamp keelLamp lampYaw lampTilt subMode flightMode sonarMap showDvlRays cruiserSonarRange echoCamera wiperSwitch jibHalyard mastPort effectsVolume spawnKind sailAero'.split(' ');
const toggleSettings=['showCompass','cruiserChartFit','cutMotors','helm','subLamp'];
const settingPanels=()=>document.querySelectorAll('.control-pane,#racePanel,#fleetRoster,#cruiserSonarPanel,#cruiserCameras,#subSensors,#subOptical,#fishFinder');
function readReset(){
  try{
    const json=sessionStorage.getItem(resetStorage);
    sessionStorage.removeItem(resetStorage);
    return JSON.parse(json);
  }catch{return null;}
}
const theme=$('theme'),musicRadio=createMusicRadio(theme);
const viewerLayout=[...document.body.children].filter(node=>node!==theme&&node.tagName!=='SCRIPT').map(node=>node.cloneNode(true));
const initialBodyStyle=document.body.style.cssText;
let localRadioRecording,localRadioUrl;
async function run(saved=readReset(),carried){
  const lifetime=new AbortController(),{signal}=lifetime;
  await loadHostFleetNetwork();
  const on=(target,type,listener,options)=>target.addEventListener(type,listener,{...options,signal});
  const cleanup=callback=>signal.addEventListener('abort',callback,{once:true});
  bindFleetNetwork(signal);
  const option=(vehicle,value=vehicle.id)=>{
    const choice=new Option(vehicle.label,value);
    if(vehicle.previewOnly)choice.dataset.solo='true';
    return choice;
  };
  if (!$('scenario-status')) $('vehicleType').replaceChildren(...selectableVehicles.map(vehicle=>option(vehicle)));
  $('spawnKind').replaceChildren(...oceanVehicles.filter(vehicle=>vehicle.capabilities.npc).map(vehicle=>option(vehicle)));
  for(const id of settingsFields){
    const field=$(id),value=saved?.fields[id];
    if(typeof value==='boolean')field.checked=value;
    else if(typeof value==='string')field.value=value;
  }
  const crtFilter=$('crtFilter'),crtOverlay=$('crtOverlay');
  const physicsTextLabels=$('physicsTextLabels'),physicsAllLabels=$('physicsAllLabels');
  if(typeof saved?.fields.physicsTextLabels!=='boolean'){
    try{physicsTextLabels.checked=localStorage.getItem('ocean-physics-text-labels')!=='off';}catch{}
  }
  physicsAllLabels.disabled=!physicsTextLabels.checked;
  on(physicsTextLabels,'change',()=>{
    physicsAllLabels.disabled=!physicsTextLabels.checked;
    try{localStorage.setItem('ocean-physics-text-labels',physicsTextLabels.checked?'on':'off');}catch{}
  });
  mountCrtFilter(crtFilter, crtOverlay, {preference: saved?.fields.crtFilter, signal});
  const keyLayout=$('keyLayout');
  let defaultKeyboardLayout=saved?.fields.keyLayout??preferredKeyboardLayout(),droneKeyboardLayout='wasd';
  keyLayout.value=defaultKeyboardLayout;
  const wasd=()=>keyLayout.value==='wasd';
  let url=new URL(location.href);
  const initialSystem=url.searchParams.get('system');
  if(vehicleCatalog[initialSystem]?.world==='ocean'&&!url.searchParams.has('control')&&!url.searchParams.has('boat')){
    url=vehicleLink(url,initialSystem);
    history.replaceState(history.state,'',url);
  }
  if(beachViews.has(url.searchParams.get('view'))&&!saved&&url.searchParams.get('waves')!=='calm')$('seaState').value='.45';
  if(agibotAvailable&&url.searchParams.get('agibot')==='walk'){
    url.searchParams.delete('agibot');
    url.searchParams.set('control','agibot');
    history.replaceState(history.state,'',url);
  }
  if(url.searchParams.get('control')==='onrt'){location.replace('./onrt.html');return;}
  musicRadio.mount(signal);
  const splitPiccard=url.searchParams.get('control')==='sub'&&url.searchParams.get('runtime')==='split';
  const packaged=document.body.dataset.defaultRuntime==='world'&&!splitPiccard;
  const lobby=()=>legacyFleetService('lobby');
  let landingSeat,entryPoint,chooseEntryHoist=false,namedRoom=carried?.namedRoom;
  let controlledSwimmer,updateDronePolicy;
  const trainer=modelTraining(signal,()=>controlledSwimmer?.(),()=>updateDronePolicy?.());
  on($('entryModelTraining'),'click',()=>trainer.open($('vehicleType').value));
  for(const button of document.querySelectorAll('[data-about-ocean]'))
    on(button,'click',()=>$('aboutOcean').showModal());
  const invitedRoom=url.searchParams.get('room')??'';
  const invited=url.searchParams.get('join')==='1';
  const needsPicker=invited&&(!validFleetRoom(invitedRoom)||(privateRoom(invitedRoom)&&!namedRoom?.channel));
  if(needsPicker||url.searchParams.has('menu')||(packaged&&!['runtime','boat','control','demo'].some(name=>url.searchParams.has(name)))){
    const choice=await chooseVehicle(url);
    if(choice.world==='tunnel'){location.assign('./yru-tunnel.html');return;}
    if(choice.world==='basin'){location.assign('./onrt.html');return;}
    url=vehicleLink(url,choice.vehicle);
    for(const key of ['room','join','fleet','fleetName','menu','spawn'])url.searchParams.delete(key);
    entryPoint=fixedSpawnPoints(choice.vehicle).find(p=>p.id===choice.spawnPoint);
    if(entryPoint?.sub||entryPoint?.surface||entryPoint?.diver||entryPoint?.drone||entryPoint?.agibot)url.searchParams.set('spawn',entryPoint.id);
    if(choice.room){
      joinRoomLink(url,choice.room,choice.fleet);
      namedRoom=choice.named;
      if(namedRoom)url.searchParams.set('fleetName',namedRoom.name);
      chooseEntryHoist=choice.spawnPoint==='choose-hoist';
      landingSeat=choice.seat;
      // Release a reservation even if the user navigates away during model loading.
      if(landingSeat)on(window,'pagehide',event=>{if(!event.persisted)landingSeat?.leave();});
    }
    history.replaceState(history.state,'',url);
  }
  const startupScreen=$('startupScreen');
  function reportStartup(status,progress){
    if(!signal.aborted)updateStartup(status,progress);
  }
  reportStartup('Loading model and scene',.05);
  const startupControls=[...document.body.children].filter(node=>node!==startupScreen&&node.tagName!=='SCRIPT');
  for(const node of startupControls)node.inert=true;
  let starting=true;
  on(window,'keydown',event=>{
    if(!starting||startupScreen.contains(event.target))return;
    event.stopImmediatePropagation();
  },{capture:true});
  const agibotWalking=agibotAvailable&&url.searchParams.get('control')==='agibot';
  let agibotPreview;
  if(agibotWalking){
    on(window,'keydown',event=>{
      const command=actionForKey(agibotPreview?.actions,event.code);
      if(!command||command==='cycleCamera'||!agibotPreview?.command||!acceptsSceneKey(event))return;
      event.preventDefault();
      event.stopImmediatePropagation();
      if(!event.repeat)agibotPreview.command(command);
    },{capture:true});
  }
  const joinRoomOnLoad=url.searchParams.has('room')&&url.searchParams.get('join')==='1';
  const requestedHull=url.searchParams.get('control')==='sloop'?'Sailboat':url.searchParams.get('boat');
  const mobile=matchMedia('(pointer: coarse)').matches||(navigator.maxTouchPoints>0&&matchMedia('(any-pointer: coarse)').matches);
  const selector=$('quality');
  let preferred;
  try{preferred=localStorage.getItem('ocean-render-quality');}catch{}
  const requestedQuality=url.searchParams.get('quality');
  selector.value=oceanQuality(mobile,saved?.fields.quality,requestedQuality,preferred);
  const effectInputs=[...$('qualityEffects').querySelectorAll('input')];
  const effectsKey=()=>'ocean-disabled-effects-'+selector.value;
  function readEffects(){
    try{return (localStorage.getItem(effectsKey())||'').split(',').filter(Boolean);}catch{return [];}
  }
  let disabledEffects=readEffects();
  let profile=oceanProfile(selector.value,mobile,disabledEffects);
  const resolution=new OceanResolution(renderInterval);
  const reflectionBudget=new WaterReflectionBudget(renderInterval);
  let reflectionView,reflectionCrowded=false;
  const captureTier=()=>waterReflectionTiers[reflectionBudget.level];
  const reflectionLabel=()=>captureTier().label;
  const speedSelect=$('simulationSpeed'),multiplayerButton=$('multiplayer');
  const requestedSpeed=saved?.fields.simulationSpeed??url.searchParams.get('speed');
  if([...speedSelect.options].some(option=>option.value===requestedSpeed))speedSelect.value=requestedSpeed;
  let playbackRate=1,timedLap=true,frameTest;
  let statsStart,statsTime,statsFrames=0,statsRunning,statsClock;
  const wreckSurvey=url.searchParams.get('demo')==='wreck';
  const initialTarget=wreckSurvey?'sub':url.searchParams.get('control');
  const selectedRole=directControls.includes(initialTarget)?initialTarget:'boat';
  const vesselConfig=vehicleForRole(selectedRole,requestedHull!=='Sailboat'),vesselCapabilities=vesselConfig.capabilities;
  const sailingMode=vehicleForRole('boat',requestedHull!=='Sailboat').runtime;
  const requestedRuntime=url.searchParams.get('runtime');
  const fullWorld=!vesselCapabilities.engine&&requestedRuntime==='world'&&requestedHull!=='Sailboat';
  const flightTakeover=carried?.flightTakeover;
  const raceCourseRuntime=Boolean(carried?.remote.npc.habitat.raceCourse);
  const mode=flightTakeover?'flight':selectedRole==='microduck'?'habitat':vesselCapabilities.engine?vesselConfig.runtime:fullWorld?'world':packaged?vesselConfig.runtime:
    requestedRuntime==='sailing'?sailingMode:null;
  let groundTab,groundTabSeenAt=-Infinity;
  const backgroundFlight=()=>mode==='flight'&&groundTab&&performance.now()-groundTabSeenAt<5000;
  if(flightTakeover)cleanup(()=>flightTakeover.lifetime.abort());
  const cruiserRuntime=carried?.cruiserRuntime??(mode==='motorboat'?{lifetime:new AbortController()}:null);
  let preserveCruiser=false;
  if(cruiserRuntime)cleanup(()=>{if(!preserveCruiser)cruiserRuntime.lifetime.abort();});
  const hasBoat=!mode||mode==='world'||mode===sailingMode;
  const hasSub=fullWorld||mode==='submarine'||(!packaged&&!mode);
  const cat=hasBoat&&(mode==='world'||mode==='sailing'||requestedHull==='Hobie16');
  const vessel=cat?'Hobie16':'Sailboat';
  document.querySelector('h1').textContent=vesselConfig.label;
  $('mainSheetStatus').hidden=!cat;
  $('trampoline').hidden=!cat;$('vangControl').hidden=false;
  $('luffControlName').textContent=cat?'Mainsail downhaul':'Boom vang';
  // Start at the default loaded waterline for each hull.
  const pinnedWeather=await loadOceanStartupWeather(url,signal);
  const pinnedWind=pinnedWeather?weatherAt(pinnedWeather,0).values:undefined;
  const weatherBearing=pinnedWind?Math.atan2(pinnedWind.north,pinnedWind.east):saved?.bearing??windBearing;
  const initialWind=pinnedWind?Math.hypot(pinnedWind.east,pinnedWind.north):$('wind').valueAsNumber;
  const start=sailingStart(cat,windBearing,weatherBearing);
  // A shared dive link uses the same positions as the picker. A respawn selection takes precedence.
  if(!saved&&!entryPoint&&url.searchParams.has('spawn')){
    const spawnRole=selectedRole==='boat'?(cat?'hobie':'sloop'):selectedRole;
    entryPoint=fixedSpawnPoints(spawnRole).find(point=>point.id===url.searchParams.get('spawn'));
  }
  const initial=entryPose(entryPoint),launchPosition=initial.spawn??saved?.spawn,subStart=initial.subStart??saved?.subStart;
  if(launchPosition)Object.assign(start,launchPosition);
  const inputs={launchHeight:cat ? .20 : .069,...start,launchSeaState:Number($('seaState').value),windEast:initialWind*Math.cos(weatherBearing),windNorth:initialWind*Math.sin(weatherBearing),currentEast:.2,currentNorth:.04,waveHeight:0,waveRoll:0,wavePitch:0,[cat?'downhaulInput':'vangInput']:.5,manualHelm:1,rudderInput:0,trimInput:0};
  function reportModelProgress({phase,received,total}){
    if(phase==='download')reportStartup('Downloading physics model',.12+.38*Math.min(1,received/total));
    else if(phase==='construct')reportStartup('Starting physics model',.53);
    else if(phase==='initialize')reportStartup('Initializing physics model',.60);
    else if(phase==='warmup')reportStartup('Warming up physics',.66);
  }
  const droneStart=initial.droneStart??saved?.droneStart;
  const helipadStart=droneStart==='committee-pad'||droneStart==='island-pad';
  const worldModule=mode?import('./world-view.mjs'):null;
  let ocean;
  const islandGround=(x,y)=>harborBed.surfaceHeight(x,y);
  const updateLanding=landingMotion(),dock={level:.84};
  let jetty;
  const boardwalkAsset=Promise.resolve(loadVehicleShell('island/boardwalk')).then(()=>{
    const shell=vehicleShell('island/boardwalk');
    let layout;
    shell.traverse(object=>{if(object.userData.centerline)layout=object.userData;});
    Object.assign(layout,surveyBoardwalk(layout,islandGround));
    layout.dock=dock;
    const surface=boardwalkSurfaceFromLayout(layout);
    const guards=boardwalkGuards(surface,layout.helipadSpurBounds,
      {...islandPad.roof,x:islandPad.x,y:islandPad.y,height:layout.deckHeight},islandGround);
    return {shell,layout,surface,guards};
  });
  // Some Chromium/ANGLE captures drop entire draws on a multisampled canvas.
  // Allow single-sample recording while keeping the chosen resolution and effects.
  const renderer=new T.WebGLRenderer({canvas:$('view'),antialias:url.searchParams.get('msaa')!=='0'});
  renderer.debug.checkShaderErrors=mpDebug||url.searchParams.has('debugShaders');
  renderer.setPixelRatio(Math.min(mobile ? .8 : 1,devicePixelRatio));renderer.toneMapping=T.ACESFilmicToneMapping;
  cleanup(()=>{renderer.dispose();renderer.forceContextLoss();});
  const frames=frameQueue(renderer.getContext());
  const sharedViewport=createBrowserViewport(renderer.domElement,$('sceneRenderer'),url,signal,{
    ocean:true,up:[0,0,1]
  });
  const scene=new T.Scene(),camera=new T.PerspectiveCamera(52,1,.045,objectDrawRange);camera.up.set(0,0,1);
  const {draw:drawSpawnEffects,prepare:prepareSpawn}=modelSpawnEffects(T,scene,renderer,signal,'z',cue=>audio.playCue(cue));
  let duckPrograms;
  function warmDuckPrograms(){
    duckPrograms??=import('./microduck-model.mjs')
      .then(({warmMicroduckPrograms})=>warmMicroduckPrograms(T,renderer,scene,camera,prepareSpawn,signal))
      .catch(error=>{
        duckPrograms=undefined;
        if(!signal.aborted)console.warn('Preparing MicroDuck graphics:',error);
      });
    return duckPrograms;
  }
  const clouds=harborClouds(T,scene);
  const islandReady=Promise.resolve(loadVehicleShell('island/harbor-island')).then(()=>
    coast(T,scene,vehicleShell('island/harbor-island'),renderer.capabilities.isWebGL2 || renderer.extensions.has('ANGLE_instanced_arrays')));
  let islandSolids,shoreCollisionGeometry;
  function islandCollisionShapes(){
    return islandSolids??=Promise.all([boardwalkAsset,islandReady]).then(([{surface,layout,guards},island])=>shoreCollisionGeometry={
      islandStructures:[...boardwalkSolids(layout,surface.sections,guards.posts),
        ...pierSolids(islandGround)],
      islandTrunks:island.userData.palmTrunkCapsules,
    });
  }
  const simulationReady=Promise.all([
    flightTakeover?.world??(mode==='motorboat'&&cruiserRuntime.world?cruiserRuntime.world:
      mode?worldModule.then(module=>module.openWorld(mode,Number($('seaState').value),undefined,mode==='sailing'?2:1,{
        start,weatherBearing,wind:initialWind,epoch:pinnedWeather?.epoch,motorStart:launchPosition,subStart,droneStart,
        raceCourse:raceCourseRuntime,airborneState:saved?.courseFlightStart,
        islandSolids:mode==='flight'||mode==='world'?islandCollisionShapes():undefined,
        warmSolver:!agibotWalking,onProgress:reportModelProgress,background:backgroundFlight,
        signal:mode==='motorboat'?cruiserRuntime.lifetime.signal:signal
      })):loadInstance(vessel,inputs)),
    hasBoat?loadVehicleShell(cat?'hobie':'sloop-hull'):null,
    hasSub?Promise.all([import('./submarine.mjs?hud=2'),loadVehicleShell('survey-pressure-housing')]):null,
    loadInstance('CompassTelemetry',{}),
    agibotWalking?import('./agibot-preview.mjs').then(({loadAgibotModel})=>loadAgibotModel(T,signal,{
      walking:true,wristCameras:url.searchParams.get('agibotWristCameras')==='1'
    })):null,
    loadVehicleShell('boston-whaler-190'),preloadSundancer()
  ]);
  const island=await islandReady;
  cleanup(()=>{island.userData.terrainTextures.dispose();island.userData.disposeRockInstances?.();island.userData.disposeRockMaps();island.userData.bed.texture.dispose();island.userData.sand.geometry.dispose();});
  island.traverse(showInLowWaterCapture);
  const [simulation,,subAssets,compass,agibotModel]=await simulationReady;
  reportStartup('Preparing graphics',.72);
  const world=mode?simulation:null;
  if(mode==='motorboat')cruiserRuntime.world=world;
  const backgroundCruiserWorld=mode==='motorboat'?null:cruiserRuntime?.world;
  const splitDive=!world&&selectedRole==='sub';
  const worldReadyAt=performance.now();
  let prev=worldReadyAt,physicsWall=worldReadyAt,acc=0;
  const rawBoat=world?world.boat:simulation;
  const hasBoatControl=name=>Boolean(world?world.hasControl(name):rawBoat?.has(name));
  const learnedHelm=hasBoat&&rawBoat?sailTrainingHelm(rawBoat,cat,$('policyCourseField'),$('policyCourse'),
    error=>{console.error(error);$('readout').textContent='Sailing policy stopped · '+error.message;},hasBoatControl):null;
  const model=learnedHelm?.model??rawBoat;
  const sailAero=$('sailAero'),sailAeroStatus=$('sailAeroStatus');
  let sailingRoom=false,roomAllowsSails=true,roomAllowsHelm=true,roomAllowsCrew=true;
  const hasMainSheetCommand=hasBoatControl('mainsheetCommand'),hasSignedJib=hasBoatControl('jibSheetCommand');
  let mainsheetTarget=-1,roomMainsheetHold=false;
  const mainsheetPosition=()=>clamp01((model.get('payout')-.012)/.578);
  const clamp01=value=>Math.max(0,Math.min(1,value));
  function commandMainsheet(target){
    mainsheetTarget=target;
    if(hasMainSheetCommand)model.set('mainsheetCommand',target);
  }
  const hasSailAero=Boolean(world?world.hasControl('sailVortexLattice'):model?.has('sailVortexLattice'));
  const hasActiveSailAero=Boolean(model?.has('activeSailAerodynamics'));
  const unsteadyOption=sailAero.querySelector('[value="2"]');
  unsteadyOption.hidden=unsteadyOption.disabled=!model?.has('activeVortexWakeRows');
  const requestedSailAero=saved?.fields?.sailAero??({'lattice':'1','unsteady':'2'}[url.searchParams.get('sailAero')]??'0');
  sailAero.value=[...sailAero.options].some(option=>option.value===requestedSailAero&&!option.disabled)?requestedSailAero:'0';
  sailAero.onchange=()=>{
    if(hasSailAero)model.set('sailVortexLattice',sailingRoom?0:Number(sailAero.value));
  };
  function updateSailAeroStatus(){
    if(!hasActiveSailAero)return;
    const requested=sailingRoom?0:Number(sailAero.value);
    const active=requested?model.get('activeSailAerodynamics'):0;
    const text=active===requested?'':active===1?'Using steady vortex lattice':'Using panel model';
    if(sailAeroStatus.value!==text)sailAeroStatus.value=text;
    if(sailAeroStatus.hidden===Boolean(text))sailAeroStatus.hidden=!text;
  }
  sailAero.onchange();
  let contactModel,contactLoad;
  const worker=world?null:createProfiledWorker(new URL('./wave-worker.mjs',import.meta.url),"Wave field");
  let waterFrame,lastWaveFrame,waterError,splitTimer,waveProfileStartedAt;
  cleanup(()=>clearTimeout(splitTimer));
  if(worker){
    worker.onmessage=({data})=>{
      const startMs=waveProfileStartedAt;
      waveProfileStartedAt=undefined;
      if(data.error){waterError=Error(data.error);return;}
      waterFrame=data;
      if(startMs!==undefined&&data.profile){
        const endMs=performance.now();
        const {startedAt,finishedAt,phases,waveFmu}=data.profile;
        recordPhysics({kind:'Wave worker batch',time:model.time,steps:10,startMs,endMs,
          wallMs:endMs-startMs,serviceMs:finishedAt-startedAt,profile:{phases,waveFmu,
            requestMs:Math.max(0,startedAt-performance.timeOrigin-startMs),
            responseMs:Math.max(0,endMs-(finishedAt-performance.timeOrigin)),unpackMs:0}});
      }
      scheduleSplit();
    };
    worker.onerror=event=>{waterError=Error(event.message);};
    cleanup(()=>worker.terminate());
  }
  function waveInputs(){
    const [east,north,heading,heel,pitch,volume]=model.getMany(['east','north','heading','heel','pitch','sectionVolume']);
    const sea=$('seaState').value;
    return {seaAmplitude:sea===longSwell?0:Number(sea),east,north,heading,heel,pitch,volume};
  }
  worker?.postMessage({init:{...waveInputs(),currentEast:inputs.currentEast,currentNorth:inputs.currentNorth,
    beamHalf:model.get('beamHalf'),stations:model.get('stationX'),separation:model.get('halfSpacing'),
    windEast:inputs.windEast,windNorth:inputs.windNorth}});
  function localSwimmerWater(){
    if(motor){
      const [x,y,,heel,pitch,heading]=world.get('boatPose');
      return ocean.swimmerWater.hullWater('motor',x,y,heading,heel,pitch);
    }
    const [x,y,heading,heel,pitch]=model.getMany(['east','north','heading','heel','pitch']);
    return ocean.swimmerWater.hullWater(cat?'hobie':'sloop',x,y,heading,heel,pitch);
  }
  let wakeTicks=0,lastSections;
  const lastDrift=new T.Vector2(),nextDrift=new T.Vector2();
  const hud=mountWorldHud(signal,selectedRole);
  const positionText=(cm,positive,negative)=>cm===0?'Centered':Math.abs(cm)+' cm '+(cm>0?positive:negative);
  const hasTraveler=cat&&['travelerEase','travelerTension','travelerSag'].every(name=>model.has(name));
  const hasJibTackle=cat&&['jibSheetPins','jibSheetLoads'].every(name=>model.has(name));
  const hasSheetPath=cat&&model.has('sheetPath');
  const hasRigGeometry=cat&&sailingRigFields.every(name=>model.has(name));
  const hasMastRotation=cat&&model.has("mastRotation");
  const sailPanels=cat?readSailPanels(model):null;
  const hasClothPanels=Boolean(sailPanels);
  const sailFields=cat?sailOutputs(model):null;
  const boat=model?sailboatMesh(T,cat,model.get('foilX')[0],sailPanels,
    model.has('blockStack')?model.get('blockStack'):undefined,
    model.has('travelerMounts')?model.get('travelerMounts'):undefined,
    model.has('forestayCordAnchor')?model.get('forestayCordAnchor'):undefined):null;
  if(boat)addSpawnedModel(scene,boat.group);
  // With ?mpdebug=1 a check can compare this boat with the copy another page draws of it.
  if(mpDebug&&boat)globalThis.oceanOwnBoat=boat;
  const compassWind=$('compassWind'),compassDetails=$('compassDetails');
  try{compassDetails.checked=saved?.fields.compassDetails??(localStorage.getItem('ocean-compass-details')==='on');}catch{}
  compassDetails.onchange=()=>{
    try{localStorage.setItem('ocean-compass-details',compassDetails.checked?'on':'off');}catch{}
    lastDial=-Infinity;
  };
  compassWind.value=cat?'apparent':'true';
  try{
    const preference=saved?.fields.compassWind??localStorage.getItem('ocean-compass-wind');
    if(preference==='apparent'||preference==='true')compassWind.value=preference;
  }catch{}
  compassWind.onchange=()=>{
    try{localStorage.setItem('ocean-compass-wind',compassWind.value);}catch{}
    lastDial=-Infinity;
  };
  const physicsToggle=$('physicsView'),physicsCanvas=$('physicsCanvas');
  const physicsLayers=$('physicsLayers'),collisionToggle=$('collisionShapes'),inertiaToggle=$('inertiaShapes');
  collisionToggle.checked=saved?.fields.collisionShapes??(url.searchParams.get('collisions')==='1');
  inertiaToggle.checked=saved?.fields.inertiaShapes??(url.searchParams.get('inertia')==='1');
  inertiaToggle.onchange=()=>{
    if(inertiaToggle.checked)url.searchParams.set('inertia','1');
    else url.searchParams.delete('inertia');
    history.replaceState(history.state,'',url);
  };
  const waveGrids=$('physicsWater'),waveLayer=$('waveLayer'),airflowToggle=$('physicsAir');
  airflowToggle.checked=saved?.fields.physicsAir??(url.searchParams.get('airflow')==='1');
  const streamToggle=$('physicsStreamlines'),streamStatus=$('streamlineStatus');
  streamToggle.checked=saved?.fields.physicsStreamlines??(url.searchParams.get('streamlines')==='1');
  let currentLinesLayer,currentLinesLoad;
  function syncCurrentLines(){
    const visible=physicsToggle.checked&&streamToggle.checked;
    camera.layers.enable(wreckStreamlineLayer);
    if(currentLinesLayer){currentLinesLayer.visible=visible;return;}
    if(!visible){streamStatus.textContent='';return;}
    streamStatus.textContent='Loading wreck streamlines…';
    currentLinesLoad??=import('./wreck-current-lines.mjs').then(m=>m.currentLines(T,scene,signal)).then(layer=>{
      currentLinesLayer=layer;layer.visible=physicsToggle.checked&&streamToggle.checked;streamStatus.textContent='';
    }).catch(error=>{currentLinesLoad=undefined;if(!signal.aborted)streamStatus.textContent=error.message;});
  }
  streamToggle.onchange=syncCurrentLines;
  const currentToggle=$('physicsCurrent');
  currentToggle.checked=saved?.fields.physicsCurrent??(url.searchParams.get('current')==='1');
  let currentLoad,currentModel,currentFailed=false,currentEnvironment,currentSubject,currentSample,priorCurrent,currentAt=-Infinity;
  function requestCurrentProbe(){
    currentLoad??=loadHarborCurrent().catch(error=>{
      console.warn('Using background water current',error);
      return loadInstance('CurrentProbe',{});
    }).then(m=>{currentModel=m;})
      .catch(error=>{currentFailed=true;console.warn('Water current probes',error);});
  }
  function sampleMappedCurrent(position,out){
    requestCurrentProbe();
    return currentModel?.sample?.(position,out)===true;
  }
  const actorCurrentPoints=new Float64Array(375);
  function sampleActorCurrents(positions){
    requestCurrentProbe();
    if(!currentModel||!currentEnvironment)return null;
    const result=[];
    for(let first=0;first<positions.length;first+=125){
      const count=Math.min(125,positions.length-first);
      for(let i=0;i<count;i++)actorCurrentPoints.set(positions[first+i],3*i);
      const points=currentModel.sample?actorCurrentPoints.subarray(0,3*count):actorCurrentPoints;
      const values=currentVelocities(currentModel,points,currentEnvironment);
      for(let i=0;i<count;i++)result.push(Array.from(values.slice(3*i,3*i+3)));
    }
    return result;
  }
  // Load the fine cell index on the UI thread only when inspecting current arrows.
  let arrowCurrent,arrowLoad;
  function requestArrowCurrent(){
    arrowLoad??=loadVehicleCurrent().then(field=>{arrowCurrent=field;})
      .catch(error=>{console.warn('Detailed wreck current arrows unavailable',error);});
  }
  const airflowInterval=125;
  let airflowModel,airflowLoad,airflowFailure,airflowFrame,previousAirflow,airflowAt=-Infinity;
  waveGrids.onchange=()=>$('waveLayerControl').hidden=!waveGrids.checked;
  waveGrids.onchange();
  let inspector,physicsEnabled=false,inspectionHull,inspectionTime,hullGridSamples;
  const pontoonTrace=pontoonPresentation();
  function physicsVisibility(){
    physicsEnabled=physicsToggle.checked;
    syncCurrentLines();
    physicsCanvas.hidden=physicsLayers.hidden=!physicsEnabled;
    world?.setPhysicsRequested(selectedRole!=='microduck'&&!agibotWalking&&physicsEnabled);
    if(physicsEnabled)inspector??=physicsView(T,physicsCanvas,$('physicsStatus'),$('view'),$('inspectPart'),signal);
    else inspector?.reset();
  }
  physicsToggle.checked=saved?.fields.physicsView??(url.searchParams.get('physics')==='1');
  physicsToggle.onchange=()=>{
    if(physicsToggle.checked)url.searchParams.set('physics','1');
    else url.searchParams.delete('physics');
    history.replaceState(history.state,'',url);
    physicsVisibility();
  };
  const cruiserViews={
    motorCabin:[[1.901,.068,.78],[3.34,0,.701]],
    motorHelm:[[-.92,-.49,1.82],[3.1,-.47,.80]],
    motorCockpit:[[-2.98,.42,1.94],[1.00,-.14,1.22]],
    ...cruiserUnderwaterViews
  };

  const motor=mode==='motorboat'?cabinCruiser(T,$('cruiserSonarCanvas'),$('cruiserChartCanvas'),world.get('driveGeometry')):null;
  const backgroundCruiser=backgroundCruiserWorld?cabinCruiser(T,undefined,undefined,backgroundCruiserWorld.get('driveGeometry')):null;
  if(backgroundCruiser)addSpawnedModel(scene,backgroundCruiser.group);
  let remoteEncounterCruiser;
  cleanup(()=>{motor?.dispose();backgroundCruiser?.dispose();remoteEncounterCruiser?.dispose();});
  if(motor){
    addSpawnedModel(scene,motor.group);
    const cameraDepth=$('cameraDepth');
    for(const [title,id] of [['Helm','motorHelm'],['Cabin','motorCabin'],['Aft cockpit','motorCockpit']]){
      cameraDepth.add(new Option(title,id));
    }
    for(const option of $('echoCamera').options){
      if(Object.hasOwn(cruiserUnderwaterViews,option.value)){
        cameraDepth.add(new Option('Underwater '+option.text.toLowerCase()+' camera',option.value));
      }
    }
  }
  const race=world?.race??await loadInstance(raceCourseRuntime?'RegattaRace':'Regatta',{...startGate,windBearing,east:model.get('east'),north:model.get('north'),utc:Date.now()/1000,
    hullStations:model.get('stationX'),hullWidths:model.get('beamHalf'),hullOffset:model.get('halfSpacing')});
  const windField=world?.wind??await loadInstance('MarineWind',{meanEast:inputs.windEast,meanNorth:inputs.windNorth,east:model.get('east'),north:model.get('north')});
  let mast,lastMastPreview=-Infinity;
  const mastPanel=$('mastPanel'),mastButton=$('mastCapture');
  const hasMastCameras=Boolean(boat?.cameraPorts.length);
  mastButton.onclick=()=>{
    if(!hasMastCameras)return;
    mastPanel.hidden=!mastPanel.hidden;
    mastButton.setAttribute('aria-expanded',String(!mastPanel.hidden));
    hud.save('mastPanel',!mastPanel.hidden);
    lastMastPreview=-Infinity;
  };
  function closeMast(){
    if(mastPanel.hidden)return;
    mastButton.click();
    (hud.activePanel==='instruments'?mastButton:$('hudInstruments')).focus({preventScroll:true});
  }
  $('mastClose').onclick=closeMast;
  on(mastPanel,'keydown',event=>{
    if(event.key==='Escape'&&!event.defaultPrevented){event.preventDefault();closeMast();}
  });
  $('mastPort').onchange=()=>{lastMastPreview=-Infinity;};
  if(hasMastCameras&&hud.enabled('mastPanel'))mastButton.click();
  function fromMast(render){
    mast??=mastCamera(T,renderer,scene,boat,objectDrawRange);
    const underwater=boat.group.localToWorld(mastPosition.fromArray(boat.cameraPorts[Number($('mastPort').value)])).z<ocean.U.tide.value;
    const fog=scene.fog,background=scene.background,dome=ocean.dome.visible,under=ocean.U.under.value;
    scene.fog=underwater?underwaterFog:null;scene.background=underwater?underwaterFog.color:null;
    ocean.dome.visible=!underwater;ocean.U.under.value=Number(underwater);
    try{return render(mast);}
    finally{scene.fog=fog;scene.background=background;ocean.dome.visible=dome;ocean.U.under.value=under;}
  }
  const mastPosition=new T.Vector3();
  $('mastExport').onclick=()=>{
    const shot=fromMast(rig=>rig.capture()),file={...shot,vehicle:vessel,simulationTime:model.time,positionENU:[model.get('east'),model.get('north'),model.get('heave')],rollPitchYaw:[model.get('heel'),model.get('pitch'),model.get('heading')],vaneRad:model.get('vane'),windTile:{sampleTime:windField.time,periodM:windField.get('period'),shape:[48,48,3],components:['east','north','roughness'],data:Array.from(windField.get('field'))}};
    const a=document.createElement('a'),href=URL.createObjectURL(new Blob([JSON.stringify(file)],{type:'application/json'}));a.href=href;a.download='mast-'+model.time.toFixed(2)+'.json';a.click();setTimeout(()=>URL.revokeObjectURL(href),10000);
  };
  if(!world){
    for(const [input,field] of [['hullStations','stationX'],['hullWidths','beamHalf'],['hullOffset','halfSpacing']])race.set(input,model.get(field));
  }
  const course=courseScene(T,scene,race),tender=mode==='whaler'?course.createWhaler():null,audio=cruiserRuntime?.audio??raceAudio(T,harborBed.shelf);
  const poweredHull=motor??tender,buoyancyPoint=new T.Vector3();
  const hasHullWake=Boolean(vesselCapabilities.wake||hasBoat);
  const islandTop=world?.get('drone.islandPad')?.[2]??island.userData.islandPadTop;
  const shorePad=course.addHelipad(scene,...course.padSize,'island',islandPad.roof);
  shorePad.position.set(islandPad.x,islandPad.y,islandTop);
  let updateVane,station,boardwalkMesh,boardwalkContacts,guardBounds,islandDress,scrub,microduckWalk,microduckWalkLoading,towelDeckHeight;
  cleanup(()=>islandDress?.dispose());
  const boardwalk=boardwalkAsset.then(({shell,layout,guards,surface})=>{
    if(!signal.aborted){
      const pier=jetty=buildPier(T,shell,islandGround);
      station=lightStation(T,layout.station,()=>ocean?.U.skyMap);
      stationVane(station.vane,...layout.station.tower,windAtPedestrian,signal)
        .then(update=>{updateVane=update;}).catch(error=>{if(!signal.aborted)console.warn(error);});
      station.group.traverse(markShadowMesh);
      scene.add(station.group);
      cleanup(station.dispose);
      const rails=guardMeshes(T,shell,guards);
      drawPadStand(T,shorePad,islandPad,harborBed,rails.getObjectByName('Boardwalk and beach access').material);
      shorePad.traverse(showInLowWaterCapture);
      shorePad.traverse(markShadowMesh);
      guardBounds=new T.Box3().setFromObject(rails).getBoundingSphere(new T.Sphere());
      rails.traverse(showInLowWaterCapture);rails.traverse(markShadowMesh);
      scene.add(rails,pier);
      cleanup(()=>rails.children.forEach(mesh=>{
        mesh.dispose();mesh.geometry.dispose();mesh.material.dispose();
      }));
      pier.traverse(showInLowWaterCapture);pier.traverse(markShadowMesh);
      cleanup(()=>pier.traverse(node=>{
        if(node.isMesh){node.geometry.dispose();node.material.dispose();}
      }));
      boardwalkMesh=shell;
      boardwalkContacts={surface,guards};
      island.userData.chartTerrain.boardwalk={centerline:surface.centerline,
        width:2*layout.halfWidth,spur:layout.helipadSpurBounds,paths:layout.beachRamp.patches,station:layout.station};
      shell.traverse(showInLowWaterCapture);scene.add(shell);
      scrub=islandScrub(T,island,shell);
      cleanup(()=>scrub.dispose());
      shell.traverse(markShadowMesh);island.traverse(markShadowMesh);
      towelDeckHeight=layout.deckHeight;
    }
    return shell;
  });
  const localDucks=(agibotWalking?undefined:carried?.localDucks)??new Map();
  const localDuckLifetimes=carried?.localDuckLifetimes??new Map();
  const duckLifetime=carried?.duckLifetime??new AbortController();
  let preserveDucks=false;
  cleanup(()=>{if(!preserveDucks)duckLifetime.abort();});
  let microduck=null,microduckId,loadingNpcMicroduck=false;
  const offlineProgress=simulationProgress(.12),registeredDucks=new Set();
  const worldClock=world??model;
  offlineProgress.add(worldClock,worldClock.time,worldClock.time);
  // The 'Frame stalled' overlay is for someone reading the timing panel; with it closed, stalls are still recorded.
  let timingOpen=false;
  const diagnostics=responsivenessLog($('stallWarning'),()=>({
    model:$('controlTarget').value||selectedRole,quality:selector.value,requestedRate:playbackRate,
    phase:starting?'startup':'runtime',
  }),signal,event=>{
    if(event.type==='long-animation-frame'||event.type==='longtask')performanceTimeline.browser(event);
  },()=>timingOpen);
  const logResponsiveness=diagnostics.record;
  let renderDiagnostics;
  function getRenderProbe(){
    renderDiagnostics??=renderProbe(renderer.getContext(),logResponsiveness,signal,
      event=>performanceTimeline.render(event));
    performanceTimeline.setGpuSupported(renderDiagnostics.gpuSupported);
    return renderDiagnostics;
  }
  const performanceTimeline=mountWorldTimeline({
    signal,targetMs:renderInterval,
    mode:mode?'World worker':'Split runtime',primaryFmu:world?.modelName??(model?vessel:undefined),
    simulationRate:()=>playbackRate,
    network:now=>remote.networkPerformance(now),
    state:()=>({running,online:speedSelect.disabled,pending:world?.oldestProfiledBatch??waveProfileStartedAt,
      npcCount:npcRosterCount,vesselCount:remote.npc.habitat.vessels.length,
      reflections:reflectionLabel()}),
    onToggle:open=>{
      timingOpen=open;
      if(!open)$('stallWarning').hidden=true;
      if(open)getRenderProbe();
      diagnostics.observe(open);
      world?.setPerformanceProfiling(open||diagnostics.monitor);
      if(open)hud.openPanel(null);
    },
  });
  if(diagnostics.monitor){getRenderProbe();world?.setPerformanceProfiling(true);}
  cleanup(()=>world?.setPerformanceProfiling(false));
  const profilePhysics=()=>!document.hidden&&(performanceTimeline.active||diagnostics.monitor);
  // Without the world worker the page steps the boat itself. That work gets the bar the worker would have.
  const pagePhysics=model&&!world?createProfiledTask(vehicleForRole('boat',cat).label):null;
  cleanup(()=>pagePhysics?.remove());
  function recordPhysics(sample){
    const event={type:'physics-batch',slowestCallMs:sample.profile?.maxStepMs,...sample};
    performanceTimeline.physics(event);
    if(sample.wallMs>=50)logResponsiveness(event);
  }
  const npcDiagnostics={active:profilePhysics,record:event=>{
    performanceTimeline.npc(event);
    if((event.wallMs??event.buildMs??0)>=50)logResponsiveness(event);
  }};
  function contactLoads(aircraft){
    const contacts=[];
    for(const [output,label] of [['peerContact','Peak peer hull load'],['sceneContact','Peak scene hull load'],
      ['rigPeerContact','Peak peer rig load'],['rigSceneContact','Peak scene rig load']]){
      const loads=model?.has(output)?model.get(output):undefined;
      if(loads?.length)contacts.push([label,Math.max(...loads)]);
    }
    const marks=race.get('markWrench');
    if(marks?.length>=36)contacts.push(['Peak mark contact force',Math.max(
      Math.hypot(marks[0],marks[1],marks[2]),Math.hypot(marks[12],marks[13],marks[14]),
      Math.hypot(marks[24],marks[25],marks[26]))]);
    if(Number.isFinite(aircraft?.immersed))contacts.push(['Drone immersion',100*aircraft.immersed,'%']);
    for(const [name,label] of [['waterLoad','Drone water force'],['droneContactWrench','Drone peer contact'],
      ['landingWrench','Drone deck and terrain contacts'],['terrainWrench','Drone static island contact'],
      ['islandPadWrench','Drone island pad contact']]){
      const force=aircraft?.[name];
      if(force?.length>=3)contacts.push([label,Math.hypot(force[0],force[1],force[2])]);
    }
    return contacts;
  }
  let lastPresentedAt,lastDrawMs;
  on(document,'visibilitychange',()=>{
    lastPresentedAt=undefined;
    reflectionBudget.pause();
  });
  const canStepMicroduck=()=>!starting&&running&&!document.hidden&&!document.querySelector('dialog[open]:not(.ground-station-side)');
  const microduckGround=islandGround;
  const microduckFootstep=({x,y,worldHeight,wood},load)=>audio.footstep([x,y,worldHeight],wood,load,camera);
  function remotePresentationEffect(model,_id,effect){
    if(model!=='microduck')return;
    if(effect.kind==='splash')splashDuck(effect.x,effect.y,effect.worldHeight,effect.load);
    if(effect.kind==='footstep'){
      microduckFootstep(effect,effect.load);
      if(url.searchParams.has('mpdebug'))globalThis.oceanRemoteDuckFootsteps=(globalThis.oceanRemoteDuckFootsteps??0)+1;
    }
  }
  function isMicroduckSubject(subject){
    if(subject)for(const duck of localDucks.values())if(duck.subject===subject)return true;
    return false;
  }
  function openMicroduckWalk(){
    microduckWalkLoading??=Promise.all([import('./microduck-play.mjs'),boardwalk,boardwalkAsset])
      .then(([{boardwalkSurface},shell,{guards}])=>{
        const roof=shorePad.getObjectByName('Island helipad roof').geometry.parameters;
        const walk=boardwalkSurface(shell,{x:islandPad.x,y:islandPad.y,width:roof.width,length:roof.height,height:islandTop},islandWalk);
        walk.obstacles={boxes:[...guards.walls,...guards.posts,...pierPosts(islandGround),...guards.boards],
          caps:[...guards.curbs,...guards.ropes,...(island.userData.palmTrunkCapsules??[])]};
        return microduckWalk=walk;
      }).catch(error=>{microduckWalkLoading=undefined;throw error;});
    return microduckWalkLoading;
  }
  mountActorSpawn($('wildlifeSpawn').querySelector('.control-fields'), {
    scene, signal,
    async placement(actor, actors) {
      const walk = await openMicroduckWalk();
      for (const along of [0, -.9, .9, -1.8, 1.8, -2.7, 2.7]) {
        const x = islandWalk.x, y = islandWalk.y + along;
        const height = walk.heightAt(x, y);
        if (!Number.isFinite(height) ||
            actors.some(other => Math.hypot(other.position.x - x, other.position.y - y) < .8)) continue;
        actor.position.set(x, y, height);
        actor.rotation.x = Math.PI / 2;
        return;
      }
      throw new Error('The island boardwalk spawn area is full.');
    },
  });
  const boardwalkAccessories=Promise.all([import('./island-boardwalk-props.mjs'),openMicroduckWalk()]).then(([{boardwalkProps},walk])=>{
    if(signal.aborted)return;
    islandDress=boardwalkProps(T,scene,islandWalk,walk.deckHeight,microduckGround,
      (x,y)=>walk.heightAt(x,y)??microduckGround(x,y),point=>audio.glassImpact(point,camera));
  }).catch(error=>console.warn('Island boardwalk accessories unavailable',error));
  let duckSpray;
  function splashDuck(x,y,z,speed){
    duckSpray??=waterStreaks(T,scene,'MicroDuck water entry',384);
    emitReentrySpray(duckSpray,{x,y,z,time:performance.now()/1000,yaw:0,eastSpeed:0,northSpeed:0,downSpeed:speed,halfBeam:.07,halfLength:.09});
    const dx=x-camera.position.x,dy=y-camera.position.y,dz=z-camera.position.z,d=Math.hypot(dx,dy,dz);
    const right=camera.matrixWorld.elements;
    audio.waterSlap(d,(dx*right[0]+dy*right[1]+dz*right[2])/Math.max(.1,d),0,Math.min(1,speed/2));
  }
  signal.addEventListener('abort',()=>duckSpray?.dispose(),{once:true});
  const pedestrianWind=new T.Vector3();
  function windAtPedestrian(x,y){
    if(!ocean)return [0,0,0];
    ocean.sampleWind(x,y,pedestrianWind);
    return [pedestrianWind.x,pedestrianWind.y,0];
  }
  const attachLocalDuck=duck=>{
    registeredDucks.add(duck);
    offlineProgress.add(duck,duck.clock(),worldClock.time);
    duck.setClockRate(frameTest?.headroom?Infinity:playbackRate);
    duck.attachView({scene,windAt:windAtPedestrian,current:()=>[model?.get('currentEast')??.2,model?.get('currentNorth')??.04,0],water:(x,y)=>ocean.sampleSurface(x,y),
      waterSnapshot:(x,y)=>ocean.waterSnapshot(x,y),splash:(x,y,z,speed)=>{
        splashDuck(x,y,z,speed);
        if(duck===microduck)duck.presentation.effect('splash',{x,y,worldHeight:z},speed);
      },ground:microduckGround,footstep:(contact,load)=>{
        microduckFootstep(contact,load);
        if(duck===microduck)duck.presentation.effect('footstep',contact,load);
      },canAdvance:canStepMicroduck,signal,
      mayStep:(time,resume)=>speedSelect.disabled||offlineProgress.canStep(duck,time,resume),
      onActuatorChange:enabled=>{
        if(duck!==microduck)return;
        duckActuator.value=enabled?'position':'electrical';
        localStorage.setItem('microduck-actuators',duckActuator.value);
      },
      reportStep:sample=>{
        offlineProgress.update(duck,sample.time,worldClock.time);
        if(!document.hidden&&running&&sample.dt>0){
          const endMs=performance.now();
          if(!starting&&duck===microduck)remote.publishAnchor(endMs,duck.subject.position,.15);
          recordPhysics({kind:'MicroDuck physics batch',time:sample.time,steps:Math.round(sample.dt*100),
            startMs:endMs-sample.wallMs,endMs,wallMs:sample.wallMs,serviceMs:sample.serviceMs});
        }
      }});
  };
  const duckActuator=$('duckActuator');
  const servoPreference=url.searchParams.get('duckActuator')??localStorage.getItem('microduck-actuators');
  duckActuator.value=servoPreference==='electrical'?'electrical':'position';
  duckActuator.onchange=()=>{
    microduck?.setPositionServo(duckActuator.value==='position');
  };
  const previewAgibot=url.searchParams.get('agibot')==='1'||agibotWalking;
  const previewRollers=previewAgibot&&url.searchParams.get('microduck')!=='walk';
  for(const duck of localDucks.values())attachLocalDuck(duck);
  if(selectedRole==='microduck'){
    const [{playMicroduck},walk]=await Promise.all([import('./microduck-play.mjs'),openMicroduckWalk()]);
    microduckId=saved?.duckId??'microduck';
    microduck=localDucks.get(microduckId);
    if(!microduck){
      const duckInstanceLifetime=new AbortController();
      const duckSignal=AbortSignal.any([duckLifetime.signal,duckInstanceLifetime.signal]);
      microduck=await playMicroduck(T,scene,islandWalk,walk,microduckGround,microduckFootstep,canStepMicroduck,
        duckSignal,null,previewRollers,!previewRollers&&duckActuator.value==='position');
      attachLocalDuck(microduck);
      localDucks.set(microduckId,microduck);
      localDuckLifetimes.set(microduckId,duckInstanceLifetime);
    }else {microduck.setController(null);duckActuator.value=microduck.positionServo?'position':'electrical';}
  }else if(localDucks.size)await openMicroduckWalk();
  else void boardwalk.catch(error=>console.warn('Island boardwalk unavailable',error));
  if(previewAgibot){
    const status=agibotWalking?$('readout'):document.createElement('output');
    if(agibotWalking)$('hudRaceStatus').hidden=true;
    else{
      status.id='agibotPreviewStatus';
      status.style.cssText='position:fixed;left:12px;bottom:58px;z-index:10;padding:6px 10px;background:#062332e8;color:white;border-radius:5px;pointer-events:none';
      document.body.append(status);
      cleanup(()=>status.remove());
    }
    status.textContent='Loading the AgiBot preview';
    const surface=agibotWalking?boardwalkAsset.then(({surface})=>surface):openMicroduckWalk();
    const attachPreview=Promise.all([import('./agibot-preview.mjs'),surface,boardwalkAsset]).then(async ([{openAgibotPreview},walk,{guards}])=>{
      const [startX,startY]=walk.centerline[0];
      const [nextX,nextY]=walk.centerline[1];
      const ramp=agibotWalking&&url.searchParams.get('spawn')==='island-ramp'&&
        walk.ramp?.patches.find(p=>p.alongX&&!p.step&&p.sw>p.se);
      const [x,y]=ramp?[ramp.x0+.4,(ramp.y0+ramp.y1)/2]:
        agibotWalking?[startX,startY]:[islandWalk.x+.7,islandWalk.y+.25];
      const heading=ramp||!agibotWalking?0:Math.atan2(nextY-startY,nextX-startX);
      agibotPreview=await openAgibotPreview(T,scene,[x,y,walk.heightAt(x,y)??walk.deckHeight],signal,{
        model:agibotModel,guards,windAt:windAtPedestrian,heading,
        heightAt:(east,north,up,slope)=>{
          const deck=walk.heightAt(east,north,slope,up);
          return deck!==null&&up>=deck-.2?deck:harborBed.surfaceHeight(east,north,slope);
        },
        wristCameras:url.searchParams.get('agibotWristCameras')==='1',
        walking:agibotWalking,report:message=>{if(status.textContent!==message)status.textContent=message;},
      });
      const requestedCamera=url.searchParams.get('view');
      addCameraOptions($('cameraDepth'),agibotPreview.views,requestedCamera==='fpv'?'agibot-fpv':requestedCamera,{signal});
      if(agibotPreview.audio)audio.attachAudio(agibotPreview.audio,signal);
      if(!agibotWalking)status.textContent=agibotPreview.source;
    });
    if(agibotWalking){
      reportStartup('Waiting for the first AgiBot walking pose',.73);
      await attachPreview;
    }else void attachPreview.catch(error=>{if(!signal.aborted)status.textContent=error.message;});
  }
  cleanup(()=>{if(!preserveCruiser)audio.dispose();});
  let lastCountdown=null,raceTick=0,lastReportedFinish=0,appliedCourseFrame,raceDefinition,courseKey='';
  const coursePlant=world??race;
  const courseSettings=$('raceCourseDialog'),courseJson=$('raceCourseJson'),courseError=$('raceCourseError');
  const courseEditor=$('openRaceCourse'),courseExample=$('raceCourseExample');
  const coursePositions=$('raceCoursePositions'),courseRows=$('raceCoursePositionRows');
  const courseInstructions=$('raceCourseInstructions'),courseInstructionPanel=$('raceCourseSailingInstructions');
  const courseDraftKey='ocean-web-race-course-draft';
  let coursePreset='triangle';
  function readCourseEditor(){
    if(coursePreset==='triangle')return null;
    if(!coursePreset)return parseRaceCourse(JSON.parse(courseJson.value));
    const coordinates=Array.from(courseRows.rows,row=>
      Array.from(row.querySelectorAll('input'),input=>input.valueAsNumber));
    return parseRaceCourse({...courseExamples[coursePreset],coordinates});
  }
  function previewCourse(){
    courseError.textContent='';
    let steps=[];
    try{
      const course=readCourseEditor();
      steps=course?describeRaceCourse(course):['Start between the pin and committee boat.',
        'Round mark 1 and then mark 2, leaving both to port.','Finish between the committee boat and pin.'];
    }catch{}
    courseInstructionPanel.hidden=!steps.length;
    courseInstructions.replaceChildren(...steps.map(step=>{
      const item=document.createElement('li');item.textContent=step;return item;
    }));
  }
  function showCourseEditor(preset,course){
    courseExample.value=coursePreset=preset;
    coursePositions.hidden=!Object.hasOwn(courseExamples,preset);
    $('raceCourseCustom').hidden=Boolean(preset);
    courseRows.replaceChildren();
    if(!preset)courseJson.value=formatRaceCourse(course??courseExamples.windwardLeeward);
    if(!coursePositions.hidden){
      course.coordinates.forEach((position,index)=>{
        const row=courseRows.insertRow(),name=courseMarkName(index);
        const label=document.createElement('th');label.scope='row';label.textContent=name;
        row.append(label);
        position.forEach((value,axis)=>{
          const input=document.createElement('input');
          input.type='number';input.step='any';input.value=value;input.style.width='min(6em, 21vw)';
          input.setAttribute('aria-label',name+(axis===0?' east':' north'));
          row.insertCell().append(input);
        });
      });
    }
    previewCourse();
  }
  courseEditor.onclick=()=>{
    let course=raceDefinition;
    if(!course)try{
      const draft=JSON.parse(localStorage.getItem(courseDraftKey));
      if(draft)course=parseRaceCourse(draft);
    }catch{}
    const matching=course&&Object.entries(courseExamples).find(([,example])=>
      example.designation===course.designation&&example.coordinates.length===course.coordinates.length&&
      JSON.stringify(example.sequence)===JSON.stringify(course.sequence));
    showCourseEditor(course?matching?.[0]??'':'triangle',course);
    courseSettings.showModal();
  };
  courseExample.onchange=()=>{
    const preset=courseExample.value;
    try{showCourseEditor(preset,preset?courseExamples[preset]:readCourseEditor());}
    catch(error){courseExample.value=coursePreset;courseError.textContent=error.message;}
  };
  courseRows.oninput=courseJson.oninput=previewCourse;
  $('applyRaceCourse').onclick=()=>{
    try{
      const course=readCourseEditor();
      if(!remote.npc.setRaceCourse(course,Math.floor(Date.now()/1000)+300))throw Error('The host sets the course.');
      try{localStorage.setItem(courseDraftKey,JSON.stringify(course,null,2));}catch{}
      courseSettings.close();
    }catch(error){courseError.textContent=error.message;}
  };
  cleanup(()=>{if(courseSettings.open)courseSettings.close();});
  const lastLaps=new Map();
  const normalizeRoom=value=>validFleetRoom(value.trim())?value.trim():publicRoom;
  let roomName=normalizeRoom(url.searchParams.get('room')??saved?.fields.roomName??'');
  if(!namedRoom&&namedRoomId(roomName)&&!privateRoom(roomName)){
    const name=url.searchParams.get('fleetName');
    namedRoom={id:roomName,name:validRoomName(name)?name:'Named server',channel:roomName};
  }
  restoreFleetHost(namedRoom);
  const roomField=$('roomName');
  roomField.value=namedRoom?.name??roomName;
  roomField.disabled=Boolean(namedRoom&&!namedRoom.host);
  const laps=lapLeaderboard(mode==='flight'?'RDD2':hasBoat?vessel:'Hobie16',roomName,$('racePanel'),signal);
  const roleRace=controlledRace((inputs,optional)=>loadInstance(inputs.courseBuoyCount?'RegattaRace':'Regatta',
    {...startGate,windBearing,externalCourse:1,...inputs},undefined,optional));
  const feedingScore=rollingFeedingScore(),raceReadout=$('hudRaceStatus'),feedingReadout=$('feedingHeat');
  let feedingIdentity;
  let scoreEpoch=0,scoreIdentity,lapStartedHere=false,scoreRoom;
  cleanup(()=>roleRace.reset());
  const ruleTracker=raceRules(),penaltyFlag=$('racePenalty'),raceLists=racePanelView($('racePanel'));
  let penaltyTurns=0,penaltyCalls=[],penaltyDegrees=0,vmgPenaltySide,raceListsAt=-Infinity;
  const turnCount=turns=>turns+' turn'+(turns===1?'':'s');
  function updatePenalty(status){
    if(!status)return;
    const {remaining,reason,degrees,wellClear}=status;
    penaltyCalls=status.calls??[];penaltyDegrees=degrees??0;
    if(remaining!==penaltyTurns){
      penaltyTurns=remaining;
      remote.setPenalty(remaining);
      if(world)world.set('finishAllowed',Number(!remaining));
      else race.set('finishAllowed',Number(!remaining));
    }
    penaltyFlag.hidden=!remaining;
    if(!remaining)return;
    const progress=wellClear?Math.min(350,Math.floor(degrees/10)*10)+'° / 360°':'Get clear before turning';
    const label='🚩 '+turnCount(remaining)+' · RRS '+reason.rule+' · '+reason.detail+' · '+progress;
    if(penaltyFlag.textContent!==label)penaltyFlag.textContent=label;
  }
  function resetPenalties(){
    ruleTracker.reset();updatePenalty({remaining:0});
  }
  function observePenalties(stage){
    if((!chatScope&&!cat)||!model||targetSelect.value!=='boat'){
      if(penaltyTurns)resetPenalties();
      return;
    }
    const [east,north,heading,speed,sheet,forces]=model.getMany(['east','north','heading','surge','sheet','peerContact']);
    const peers=new Map();
    for(const [slot,peer] of remote.contactPeers.entries()){
      const at=slot*9;
      const kind=peerCollisionSamples?.[at+8];
      if(peer&&kind<2&&peerCollisionSamples[at]>.5)peers.set(peer.id,{
        east:peerCollisionSamples[at+1],north:peerCollisionSamples[at+2],heading:peerCollisionSamples[at+3],
        cat:kind===1,sheet:peer.sheet,force:forces?.[slot]??0});
    }
    const [loads,countdown]=race.getMany(['markWrench','countdown']);
    const marks=raceBuoyPositions(race).map(([x,y],i)=>({
      east:x,north:y,force:loads?Math.hypot(...loads.slice(12*i,12*i+3)):0}));
    const windFrom=ocean.U.bearing.value+Math.PI;
    const status=ruleTracker.update({time:model.time,stage,countdown,boat:{east,north,heading,speed,sheet,cat},peers,marks,windFrom});
    if(status?.turnSide!==undefined&&status.turnSide!==vmgPenaltySide&&world?.hasControl('vmgPenaltySide')){
      vmgPenaltySide=status.turnSide;
      world.set('vmgPenaltySide',vmgPenaltySide);
    }
    updatePenalty(status);
  }
  const chatPanel=$('roomChat'),chatTitle=$('roomChatTitle'),chatButton=$('openChat'),chatLog=$('chatLog'),chatInput=$('chatMessage');
  let chatScope=null,chatPeers=0,chatConnectionIssue='',unread=0;
  const chatWaiting="Waiting for someone to join this room.";
  function chatBadge(){
    const count=unread?' ('+unread+')':'';
    chatTitle.textContent='Room chat'+count;
    chatButton.textContent='Chat'+count;
  }
  function chatMessage(name,message){
    const row=document.createElement('li'),sender=document.createElement('strong');
    sender.textContent=name;
    row.append(sender,message);chatLog.append(row);
    if(chatLog.children.length>60)chatLog.firstElementChild.remove();
    if(chatPanel.open)chatLog.scrollTop=chatLog.scrollHeight;
    else{unread=Math.min(99,unread+1);chatBadge();}
  }
  let manualWeatherBearing=weatherBearing;
  const weather={
    read:()=>({wind:Number($('wind').value),bearing:ocean.U.bearing.value,sea:$('seaState').value,sky:$('sky').value,storm:$('storm').checked}),
    apply(settings){
      if(settings.wind!==undefined)$('wind').value=settings.wind;
      if(settings.bearing!==undefined)manualWeatherBearing=settings.bearing;
      if(settings.wind!==undefined||settings.bearing!==undefined)applyWind();
      if(settings.sea!==undefined){$('seaState').value=settings.sea;applySea();}
      if(settings.sky!==undefined)$('sky').value=settings.sky;
      if(settings.storm!==undefined)$('storm').checked=settings.storm;
    }
  };
  const weatherSettings=mountWeatherSettings($('environmentSettings'),{
    origin:worldOrigin,signal,clock:()=>world?world.time+.01*world.scheduledSteps:model?.time??0,
    onClock:()=>{$('sky').value='Clock';},preset:()=>{
      const wind=$('wind').valueAsNumber, bearing=manualWeatherBearing, storm=$('storm').checked;
      return {east:wind*Math.cos(bearing),north:wind*Math.sin(bearing),rain:storm?18:0,low:storm?1:0};
    },
  });
  $('showPlanetClouds').checked=url.searchParams.get('clouds')!=='off';
  if(pinnedWeather)weatherSettings.loadPinned(pinnedWeather);
  else if(url.searchParams.get('weather')==='live')weatherSettings.setMode('live');
  const chat={
    connected(room,peerCount,issue=''){
      if(chatScope===room&&chatPeers===peerCount&&chatConnectionIssue===issue)return;
      chatConnectionIssue=issue;
      if(chatScope!==room){
        chatScope=room;
        if(model)resetPenalties();
        chatButton.hidden=!room;
        chatPanel.hidden=!room;
        chatPanel.open=Boolean(room)&&hud.enabled('roomChat');
        chatLog.replaceChildren();
        chatInput.value='';
        unread=0;chatBadge();
      }
      chatPeers=peerCount;
      $('chatInvite').hidden=$('chatRoomQr').hidden=!room||peerCount>0;
      $('chatStatus').value=room&&!peerCount?(chatConnectionIssue||chatWaiting):'';
    },
    receive:chatMessage
  };
  const remote=carried?.remote??fleet(T,scene,roomName,$('online'),weather,$('crew'),laps,playImagingHit,chat,audio.finishGun,removedFromFleet,remotePresentationEffect);
  const listening=duckListening(T,()=>audio.choraleOutput,signal,remote.npc);
  const chorale=microduckChorale(remote.duckRadio,()=>audio.choraleOutput,signal,(id,position,rms)=>listening.voices.set(id,{id,position,rms}));
  const duckSong=$('duckSong');
  const grabRope=$('duckGrab'),taxiCall=$('duckTaxiCall');
  const taxiChirp=new URL('./microduck/Resources/Audio/taxi-chirp.wav',import.meta.url);
  function taxiAvailable(){
    if(remote.npc.host&&!remote.npc.habitat.vessels.some(v=>v.kind==='drone')){
      const id=remote.npc.spawn('drone',remote.seaTime(world?.time??model.time,performance.now()));
      if(id)syncNpcVessels(remote.npc.habitat.vessels);
      else showSpawnResult('error',spawnRestriction('drone')||'No RDD2 available');
    }
  }
  function hearTaxiCall(point){
    const dx=point[0]-camera.position.x,dy=point[1]-camera.position.y,dz=point[2]-camera.position.z;
    const d=Math.hypot(dx,dy,dz),right=camera.matrixWorld.elements;
    if(d<60)void audio.playCue(taxiChirp,.7/(1+(d/5)**2),(dx*right[0]+dy*right[1]+dz*right[2])/Math.max(1,d));
    taxiAvailable();
  }
  remote.npc.onTaxiCall=hearTaxiCall;
  signal.addEventListener('abort',()=>{if(remote.npc.onTaxiCall===hearTaxiCall)remote.npc.onTaxiCall=undefined;},{once:true});
  on(taxiCall,'click',()=>{
    if(!microduck)return;
    microduck.callTaxi();const point=microduck.subject.position.toArray();
    remote.npc.announceTaxiCall(point);hearTaxiCall(point);
  });
  on(grabRope,'click',()=>microduck?.useBeak());
  duckSong.value='off';
  const refreshRepositories=bindRepositoryMenu(remote.repositoryModels,signal,()=>camera.getWorldDirection(new T.Vector3()).multiplyScalar(8).add(camera.position).toArray());
  const playerNameField=$('playerName'),savePlayerName=bindPlayerName(playerNameField,remote.setPlayerName);
  playerNameField.onchange=savePlayerName;
  playerNameField.onkeydown=event=>{if(event.key==='Enter'){event.preventDefault();if(savePlayerName())playerNameField.blur();}};
  function observeNpcFinish(number,row,status){
    laps.observeNpc(number,row,status,remote.npcName('npc-'+number));
    remote.recordFinish(status.heatStart,status.heatStart+status.elapsed,number);
  }
  const goBelow=$('goBelow'),anchorSwitch=$('anchorSwitch'),anchorReadout=$('anchorReadout'),wiperSwitch=$('wiperSwitch');
  const fuelReadout=$('fuelReadout'),bilgeSwitch=$('bilgeSwitch'),bilgeReadout=$('bilgeReadout');
  for(const control of document.querySelectorAll('[data-cruiser-control]'))control.hidden=Boolean(tender);
  let anchorLowered=cruiserRuntime?.anchorLowered??false,bilgeOn=cruiserRuntime?.bilgeOn??false;
  const cabinView=$('cabinControls'),cabinLight=$('cabinLight'),cabinRadio=$('cabinRadio'),integrityDisplay=$('cruiserIntegrity');
  const radioState=$('cabinRadioState'),radioStatus=$('cabinRadioStatus');
  const radioLocation=new URL('./assets/audio/spanish-ladies-radio.mp3',import.meta.url);
  const cruiserLampControls=['searchLamp','keelLamp','cameraKeelLamp'].map($);
  const encounterVariables=['encounterShark','structuralImpact','hullIntegrity','flooding','damagePanels','encounterHealth','boatDamage'];
  const targetData=new Float64Array(24*7),targetIds=Array(24).fill(null);
  let radio=cruiserRuntime?.radio,placeRadio=cruiserRuntime?.placeRadio,cabinLit=cruiserRuntime?.cabinLit??false;
  let radioRequested=cruiserRuntime?.radioRequested??false,radioCommand=0;
  let cruiserPowerLost=false,encounterStarted=cruiserRuntime?.started??false,encounterSession=cruiserRuntime?.session;
  let encounterFrame,lastImpact=cruiserRuntime?.lastImpact??0,lastHostCruiser;
  const cruiserSunk=(shark,damage)=>damage?.[2]>=2||shark?.[0]===4;
  const controlsEncounter=()=>multiplayerButton.getAttribute('aria-pressed')!=='true'||remote.connected&&remote.npc.host;
  function mayStartEncounter(){
    return Boolean(motor&&world.hasEncounter&&controlsEncounter());
  }
  function isEncounterNight(){
    const setting=$('sky').value;
    return setting==='Moonlit'||setting==='Night'||setting==='Cycle'&&ocean.U.sunDir.value.z<-.05;
  }
  function goBelowDeck(){
    if(!motor||animalId)return;
    cameraMenu.value=cameraMenu.value==='motorCabin'?'motorHelm':'motorCabin';
    cameraMenu.dispatchEvent(new Event('change'));
    viewport.focus();
  }
  goBelow.onclick=goBelowDeck;
  function toggleAnchor(){
    if(!(motor||tender)||!world.hasAnchor||animalId)return;
    anchorLowered=!anchorLowered;
    world.set('lowerAnchor',Number(anchorLowered));
    anchorSwitch.setAttribute('aria-pressed',String(anchorLowered));
    anchorSwitch.textContent=anchorLowered?'Raise anchor (C)':'Lower anchor (C)';
  }
  function drawDriveAnchor(boat){
    const anchor=world.get('anchorState');
    boat.setAnchor(anchor,world.get('anchorGuide'));
    if(!anchor)return;
    const holding=world.get('anchorHolding');
    const state=!anchorLowered?'Raising anchor':anchor[11]<.5?'Lowering anchor':
      holding?.[0]>.5?(world.get('anchor.horizontalSpeed')>.12?'Anchor dragging':'Anchor set'):
      holding?.[0]>.03?'Anchor setting':'Anchor on seabed';
    anchorReadout.textContent=anchor[10]<.22?'Anchor stowed':state+' · '+anchor[10].toFixed(1)+' m of rode';
  }
  if(backgroundCruiser){
    backgroundCruiser.setCabinLight(cabinLit);
    backgroundCruiser.setRadio(radioRequested);
  }
  anchorSwitch.onclick=toggleAnchor;
  anchorSwitch.setAttribute('aria-pressed',String(anchorLowered));
  anchorSwitch.textContent=anchorLowered?'Raise anchor (C)':'Lower anchor (C)';
  bilgeSwitch.setAttribute('aria-pressed',String(bilgeOn));
  bilgeSwitch.onclick=()=>{
    if(!(motor||tender)||animalId||cruiserPowerLost||!world.hasControl('bilgePump'))return;
    bilgeOn=!bilgeOn;
    world.set('bilgePump',Number(bilgeOn));
    bilgeSwitch.setAttribute('aria-pressed',String(bilgeOn));
  };
  const drivePanel=$('cruiserDrives'),driveMode=$('driveMode'),autoTabs=$('autoTabs');
  drivePanel.hidden=!motor||!world.hasControl('driveMode');
  if(!drivePanel.hidden){
    const setControls=()=>{
      world.set('driveMode',Number(driveMode.value));
      world.set('autoTabs',Number(autoTabs.checked));
      world.set('tabCommand',[Number($('portTab').value),Number($('starboardTab').value)]);
      $('manualTabs').hidden=autoTabs.checked;
      $('pivotHint').hidden=driveMode.value==='0';
    };
    drivePanel.oninput=setControls;
    setControls();
  }
  $('wiperControl').hidden=!motor||!world.hasWiper;
  wiperSwitch.onchange=()=>{if(motor&&world.hasWiper)world.set('wiperSwitch',Number(wiperSwitch.checked));};
  if(motor)wiperSwitch.onchange();
  function toggleCabinLight(){
    if(cruiserPowerLost)return;
    cabinLit=!cabinLit;
    if(world.hasControl('bilgePump'))world.set('bilgePump',Number(bilgeOn));
    motor.setCabinLight(cabinLit);
    cabinLight.setAttribute('aria-pressed',String(cabinLit));
  }
  function setRadioIndicator(on){
    (motor??backgroundCruiser)?.setRadio(on);
    cabinRadio.setAttribute('aria-pressed',String(on));
    radioState.textContent=on?'On':'Off';
  }
  function prepareCabinRadio(){
    if(radio)return;
    radio=new Audio();
    radio.preload='auto';
    radio.loop=true;
    radio.src=localRadioUrl??radioLocation.href;
  }
  function stopRadio(){
    radioCommand++;
    radioRequested=false;
    radio?.pause();
    setRadioIndicator(false);
    radioStatus.value='';
  }
  async function toggleRadio(){
    if(!motor||cruiserPowerLost||cameraMenu.value!=='motorCabin')return;
    if(radioRequested){stopRadio();return;}
    const command=++radioCommand;
    radioRequested=true;
    setRadioIndicator(true);
    radioStatus.value='Starting…';
    try{
      if(!audio.enabled)enableSound();
      prepareCabinRadio();
      placeRadio??=audio.connectCabinRadio(radio);
      placeRadio(motor.cabinObjects.get('radio'),camera);
      if(radio.error)radio.load();
      const playback=radio.play();
      if(!encounterStarted&&mayStartEncounter()&&isEncounterNight()){
        encounterStarted=true;
        encounterSession=remote.connected?remote.npc.session:null;
      }
      await playback;
      if(!signal.aborted&&command===radioCommand)radioStatus.value='';
    }catch(error){
      if(signal.aborted||command!==radioCommand)return;
      stopRadio();
      radioStatus.value='Playback failed. Press Radio to retry.';
      console.warn('Cabin radio playback unavailable',error);
    }
  }
  cabinLight.onclick=()=>{if(motor)toggleCabinLight();};
  cabinRadio.onclick=toggleRadio;
  const radioPicker=$('radioRecording'),radioTrack=$('radioRecordingStatus'),resetRadioTrack=$('resetRadioRecording');
  $('localCabinRadio').hidden=!motor;
  function displayRadioTrack(){
    radioTrack.value=localRadioRecording?.name??'Bundled Spanish Ladies';
    resetRadioTrack.hidden=!localRadioRecording;
  }
  function setRadioTrack(file){
    stopRadio();
    if(localRadioUrl)URL.revokeObjectURL(localRadioUrl);
    localRadioRecording=file;
    localRadioUrl=file?URL.createObjectURL(file):undefined;
    if(radio)radio.src=localRadioUrl??radioLocation.href;
    displayRadioTrack();
  }
  radioPicker.onchange=()=>{
    if(radioPicker.files.length)setRadioTrack(radioPicker.files[0]);
  };
  resetRadioTrack.onclick=()=>{
    radioPicker.value='';
    setRadioTrack(undefined);
  };
  displayRadioTrack();
  cleanup(()=>{
    cabinLight.onclick=cabinRadio.onclick=null;
    if(!preserveCruiser&&radio)stopRadio();
  });
  if(motor){
    if(world.hasControl('bilgePump'))world.set('bilgePump',Number(bilgeOn));
    motor.setCabinLight(cabinLit);
    cabinLight.setAttribute('aria-pressed',String(cabinLit));
    setRadioIndicator(radioRequested);
    anchorSwitch.setAttribute('aria-pressed',String(anchorLowered));
    anchorSwitch.textContent=anchorLowered?'Raise anchor (C)':'Lower anchor (C)';
  }
  function refreshCabinControls(){
    cabinView.hidden=!motor||Boolean(animalId)||cameraMenu.value!=='motorCabin';
    if(!cabinView.hidden&&!cruiserPowerLost)prepareCabinRadio();
    cabinLight.disabled=cruiserPowerLost;
    cabinRadio.disabled=cruiserPowerLost;
    cabinRadio.title=cruiserPowerLost?'Cruiser power lost':!mayStartEncounter()?'The room host can start the night encounter':
      isEncounterNight()?'Cabin radio':'Switch to Moonlit for the night encounter';
    for(const field of cruiserLampControls)field.disabled=cruiserPowerLost;
    goBelow.hidden=!motor||Boolean(animalId);
    goBelow.textContent=cameraMenu.value==='motorCabin'?'Back to helm':'Go below';
    anchorSwitch.hidden=!(motor||tender)||!world.hasAnchor||Boolean(animalId);
    anchorReadout.hidden=anchorSwitch.hidden;
    bilgeSwitch.hidden=!(motor||tender)||Boolean(animalId)||!world.hasControl('bilgePump');
    bilgeReadout.hidden=bilgeSwitch.hidden;
    bilgeSwitch.disabled=cruiserPowerLost;
  }
  function checkCruiserPower(simulation,cruiser){
    if(cruiserPowerLost||!cruiserSunk(simulation.get('encounterShark'),simulation.get('boatDamage')))return;
    cruiserPowerLost=true;cabinLit=false;
    bilgeOn=false;
    if(simulation.hasControl('bilgePump'))simulation.set('bilgePump',0);
    bilgeSwitch.setAttribute('aria-pressed','false');
    bilgeSwitch.disabled=true;
    cruiser.setElectricalPower(false);
    cabinLight.setAttribute('aria-pressed','false');
    stopRadio();
    refreshCabinControls();
  }
  function encounterId(id){
    let hash=2166136261;
    for(let i=0;i<id.length;i++)hash=Math.imul(hash^id.charCodeAt(i),16777619);
    return (hash>>>0)||1;
  }
  const piccardEncounterRadius=.36,piccardEncounterMass=18; // Dry vehicle envelope and mass, metres and kg.
  function updateEncounterTargets(simulation,now){
    const rows=new Map();
    function record(id,type,x,y,z,radius,mass){
      if([x,y,z].every(Number.isFinite))rows.set(id,[encounterId(id),type,x,y,z,radius,mass]);
    }
    if(backgroundCruiser){
      const id=remote.npc.self??'local';
      if(model&&!animalId&&!drone?.active&&!sub?.active){
        const [x,y,z]=model.getMany(['east','north','heave']);
        record(id,1,x,y,z,2.2,cat?205:1900);
      }else if(tender&&!animalId)record(id,1,...tender.group.position.toArray(),1.55,1256);
      else if(drone?.active)record(id,3,...drone.position,.6,4);
      else if(sub?.active)record(id,4,...sub.mesh.position.toArray(),piccardEncounterRadius,piccardEncounterMass);
    }
    for(const {id,kind,model,x,y,z,hull} of remote.vessels(now)){
      if(kind==='whaler'||model==='whaler'){
        record(id,1,x,y,z,1.55,1256);
      }else{
        record(id,hull?1:kind==='sub'?4:3,x,y,z,hull===3?2.5:hull?2.2:kind==='sub'?piccardEncounterRadius:.6,
          hull===3?6890:hull===2?1900:hull?345:kind==='sub'?piccardEncounterMass:4);
      }
    }
    for(const [id,{kind}] of remote.npc.animals){
      const position=visitors.cameraSubject(id)?.position;
      if(position)record(id,2,position.x,position.y,position.z,kind==='whale'?3.2:kind==='manta'?2.75:kind==='diver'?.75:1.6,kind==='whale'?25000:kind==='manta'?420:kind==='diver'?90:870);
    }
    for(const [i] of remote.npc.habitat.gulls.entries()){
      const id='gull-'+(i+1),position=visitors.cameraSubject(id)?.position;
      if(position)record(id,3,position.x,position.y,position.z,.32,1);
    }
    for(const [i,{kind}] of remote.npc.habitat.vessels.entries()){
      const id='npc-'+(i+1),position=npcTraffic?.subject(id)?.position;
      if(!position)continue;
      const hull=kind==='hobie'||kind==='sloop'||kind==='motorboat';
      record(id,hull?1:kind==='sub'?4:3,position.x,position.y,position.z,hull?2.2:kind==='sub'?piccardEncounterRadius:.65,
        kind==='motorboat'?6890:kind==='sloop'?1900:kind==='hobie'?345:kind==='sub'?piccardEncounterMass:4);
    }
    for(let i=0;i<targetIds.length;i++){
      if(!rows.has(targetIds[i]))targetIds[i]=null;
    }
    for(const id of rows.keys()){
      if(targetIds.includes(id))continue;
      const index=targetIds.indexOf(null);
      if(index<0)break;
      targetIds[index]=id;
    }
    targetData.fill(0);
    for(const [i,id] of targetIds.entries())if(id!==null)targetData.set(rows.get(id),i*7);
    simulation.set('encounterTargets',targetData);
  }
  const damagePoint=new T.Vector3();
  const backgroundCruiserPose=new Float64Array(10),noLandingLoad=new Float64Array(6);
  function supplyDroneDecks(now){
    if(!drone)return;
    const [east,north]=drone.position;
    if(drone.hasVesselDecks){
      const local=backgroundCruiserWorld?
        (backgroundCruiser.group.visible?backgroundCruiserWorld.get('landingDeck'):undefined):null;
      drone.surfaceDecks(remote.nearbyDecks(east,north,now,npcTraffic?.deckRows,remoteEncounterCruiser?.group.visible,local));
    }else if(mode==='flight')world.set('peerDeck',remote.nearbyDeck(east,north,now));
  }
  let lastCruiserTime,cruiserStepDebt=0;
  function updateEncounter(now,t,roomTime,running){
    const simulation=motor?world:backgroundCruiserWorld,localCruiser=motor??backgroundCruiser;
    if(localCruiser&&simulation.hasEncounter){
      const ownsEncounter=encounterStarted&&controlsEncounter()&&
        (remote.connected?encounterSession===remote.npc.session:encounterSession===null);
      simulation.set('startEncounter',Number(ownsEncounter));
      if(ownsEncounter)updateEncounterTargets(simulation,now);
      const rows=encounterVariables.map(simulation.get);
      const deck=key=>simulation.get('encounter.deck.'+key)??simulation.get('boat.encounter.deck.'+key);
      localCruiser.updateDamage(rows[2],rows[3],rows[4],simulation.time,deck('bowDepth'),deck('deckDepth'),deck('intoCabin'),
        simulation.get('engine')?.[1],simulation.get('driveState'));
      if(backgroundCruiser){
        const elapsed=Math.min(.25,Math.max(0,t-(lastCruiserTime??t)));
        lastCruiserTime=t;
        backgroundCruiser.group.visible=ownsEncounter;
        if(ownsEncounter){
          checkCruiserPower(simulation,backgroundCruiser);
          const pose=simulation.get('boatPose'),engine=simulation.get('engine');
          const lamps=cruiserRuntime.lamps.slice();
          if(cruiserPowerLost)lamps[0]=lamps[1]=0;
          backgroundCruiser.group.position.fromArray(pose);
          backgroundCruiser.group.rotation.set(pose[3],pose[4],pose[5],'ZYX');
          backgroundCruiser.update(simulation.time,engine[0],engine[3],lamps,roomTime);
          backgroundCruiser.setAnchor(simulation.get('anchorState'),simulation.get('anchorGuide'));
          backgroundCruiserPose.set(pose);
          backgroundCruiserPose.set(lamps,6);
          rows.push(backgroundCruiserPose);
          if(running){
            if(simulation.hasLandingLoad)simulation.set('droneLandingLoad',drone?.vesselLandingLoad(0)??noLandingLoad);
            simulation.set('windSpeed',ocean.U.wind.value);
            simulation.set('windBearing',ocean.U.bearing.value);
            simulation.set('seaState',Number($('seaState').value));
            if(simulation.hasSeaClock)simulation.set('seaClockOffset',roomTime-simulation.time);
            cruiserStepDebt=Math.min(.25,cruiserStepDebt+elapsed);
            cruiserStepDebt=Math.max(0,cruiserStepDebt-.01*simulation.advance(Math.floor(cruiserStepDebt/.01),false,playbackRate));
          }else{
            cruiserStepDebt=0;
            simulation.clearQueued();
          }
        }
      }
      if(ownsEncounter&&rows[0][0])remote.sendEncounter(now,rows);
      encounterFrame=ownsEncounter&&rows[0][0]?rows:remote.receiveEncounter(now);
    }else{
      encounterFrame=remote.receiveEncounter(now);
    }
    const parkedPose=remote.npc.host?undefined:encounterFrame?.[7];
    if(parkedPose){
      if(!remoteEncounterCruiser){remoteEncounterCruiser=cabinCruiser(T);addSpawnedModel(scene,remoteEncounterCruiser.group);}
      remoteEncounterCruiser.group.visible=true;
      remoteEncounterCruiser.group.position.fromArray(parkedPose);
      remoteEncounterCruiser.group.rotation.set(parkedPose[3],parkedPose[4],parkedPose[5],'ZYX');
      remoteEncounterCruiser.update(t,0,0,parkedPose.slice(6),roomTime);
    }else if(remoteEncounterCruiser)remoteEncounterCruiser.group.visible=false;
    const hostCruiser=parkedPose?remoteEncounterCruiser:remote.hostCruiser();
    if(hostCruiser&&encounterFrame){
      hostCruiser.updateDamage(encounterFrame[2],encounterFrame[3],encounterFrame[4],roomTime);
      hostCruiser.setElectricalPower(!cruiserSunk(encounterFrame[0],encounterFrame[6]));
    }
    if(lastHostCruiser&&(lastHostCruiser!==hostCruiser||!encounterFrame)){
      lastHostCruiser.updateDamage([100,100,100,100,100,100],new Float64Array(30),new Float64Array(18),t);
      lastHostCruiser.setElectricalPower(true);
    }
    lastHostCruiser=encounterFrame?hostCruiser:undefined;
    visitors.showBreakwater(encounterFrame?.[0],roomTime);
    const damage=motor&&world.hasEncounter?world.get('boatDamage'):undefined;
    integrityDisplay.hidden=!damage||(damage[0]>=100&&damage[1]<1);
    if(!integrityDisplay.hidden)integrityDisplay.textContent=
      `Hull ${Math.round(damage[0])}% · ${Math.round(damage[1])} kg aboard${cruiserPowerLost?' · Submerged · Power lost':''}`;
    let rate=0,distance=Infinity;
    if(encounterFrame){
      const [,impact,,flood]=encounterFrame;
      if(impact[0]>0&&impact[0]!==lastImpact&&running){
        damagePoint.fromArray(impact,3);
        const offset=damagePoint.sub(camera.position),right=camera.matrixWorld.elements;
        const range=offset.length(),pan=(offset.x*right[0]+offset.y*right[1]+offset.z*right[2])/Math.max(2,range);
        audio.structureImpact(impact[2],range,pan,camera.position.z<ocean.U.tide.value);
      }
      lastImpact=impact[0];
      const cruiser=hostCruiser??localCruiser;
      if(cruiser)distance=camera.position.distanceTo(cruiser.group.position);
      if(running)for(let i=1;i<flood.length;i+=5)rate+=Math.max(0,flood[i]);
    }else lastImpact=0;
    audio.floodSound(rate,distance);
  }
  camera.layers.enable(1);camera.layers.enable(3);camera.layers.enable(14);camera.layers.enable(fishBodies.fishCollisionLayer);
  let npcTraffic=carried?.npcTraffic,npcTrafficLoad,npcRows,npcRaceUtc,npcDisplayUtc,npcCamCount=0;
  let preferredFleet=Number(url.searchParams.get('fleet'));
  if(!Number.isSafeInteger(preferredFleet)||preferredFleet<1||preferredFleet>1000000)preferredFleet=1;
  let seat=carried?.seat,advertising;
  const listingStatus=$('fleetListingStatus');
  // A guest of a listed server expects its host: if the server stays listed and nobody connects, say the connection
  // failed (fleet-peer-expectation.mjs), as a join error would.
  let hostWatch;
  function watchForHost(){
    hostWatch?.abort();hostWatch=null;
    if(!remote.connected||!namedRoom||namedRoom.host)return;
    hostWatch=new AbortController();
    const expectation=peerExpectation(),room=namedRoom.id;
    let listed=false;
    observeDirectory({signal:hostWatch.signal,onList:rows=>{listed=rows.some(row=>row.id===room);}});
    const timer=setInterval(()=>remote.setUnanswered(expectation.update({listed,connected:remote.hasPeers,now:performance.now()})),1000);
    hostWatch.signal.addEventListener('abort',()=>{clearInterval(timer);remote.setUnanswered(false);},{once:true});
  }
  cleanup(()=>hostWatch?.abort());
  function advertiseFleet(){
    watchForHost();
    advertising?.abort();advertising=null;
    listingStatus.textContent='';
    if(!remote.connected)return;
    if(!namedRoom&&roomName!==publicRoom){
      listingStatus.textContent='Unlisted room. Share the room QR or copy its link. To appear in the server list, choose Host a server from the main menu.';
      return;
    }
    advertising=new AbortController();
    observeDirectory({signal:advertising.signal,onStatus:message=>{listingStatus.textContent=message;},getFleet:()=>{
      if(namedRoom&&remote.hasPeers)namedRoom.confirmed=true;
      if(!remote.connected||!remote.npc.host)return null;
      const count=Math.min(10,remote.peerCount+1);
      if(namedRoom){
        return namedRoom.host||namedRoom.confirmed?{id:namedRoom.id,name:namedRoom.name,count}:null;
      }
      return {fleet:preferredFleet,count};
    }});
  }
  cleanup(()=>advertising?.abort());
  function leaveFleet(){
    landingSeat?.leave();landingSeat=null;
    advertising?.abort();advertising=null;hostWatch?.abort();hostWatch=null;
    listingStatus.textContent='';
    remote.leave();
    seat?.leave();seat=null;
  }
  function watchSeat(current){
    current.onExpired=()=>{
      if(seat!==current)return;
      seat=null;
      // Keep healthy peer links and the room state across a legacy service outage.
    };
  }
  if(seat)watchSeat(seat);
  function roomInviteUrl(){
    const link=joinRoomLink(new URL(new URL(usualAddress(location.href)).pathname,location.origin),roomName,preferredFleet);
    if(namedRoom)link.searchParams.set('fleetName',namedRoom.name);
    link.searchParams.set('menu','fleet');return link;
  }
  const roomQrDialog=$('roomQrDialog');
  $('chatRoomQr').onclick=$('showRoomQr').onclick=async()=>{
    const link=roomInviteUrl();
    try{
      const {qrcode}=await import('./vendor/qrcode-2.0.4.mjs');
      if(signal.aborted)return;
      const code=qrcode(0,'M');
      code.addData(link.href);
      code.make();
      $('roomQrImage').src=code.createDataURL(8,32);
      $('roomQrName').textContent=(namedRoom?.name??roomName)+(seat?' · Fleet '+seat.fleet:'')+' · '+link.host;
      if(!roomQrDialog.open)roomQrDialog.showModal();
    }catch(error){
      if(!signal.aborted)$('online').textContent='Could not display the room QR code.';
      console.error(error);
    }
  };
  cleanup(()=>{if(roomQrDialog.open)roomQrDialog.close();});
  let joinAttempt=0;
  function removedFromFleet(){
    if(carried)carried.online=false;
    url.searchParams.delete('join');
    history.replaceState(history.state,'',url);
    void multiplayer(false);
    $('online').textContent='Removed from the room by the host.';
  }
  async function multiplayer(on){
    const attempt=++joinAttempt;
    multiplayerButton.setAttribute('aria-pressed',String(on));
    updatePlayback();
    $('invite').hidden=true;
    if(!on){leaveFleet();return;}
    const unavailable=multiplayerUnavailable();
    if(unavailable){
      multiplayerButton.setAttribute('aria-pressed','false');
      updatePlayback();
      $('online').textContent=unavailable;
      return;
    }
    $('online').textContent='Joining…';
    try{
      const network=fleetNetwork();
      const [transport]=await Promise.all([fleetSignaling(network),warmDuckPrograms()]);
      if(signal.aborted||attempt!==joinAttempt)return;
      const reservation=landingSeat??(!namedRoom?await optionalFleetSeat(lobby(),roomName,preferredFleet):null);
      landingSeat=null;
      if(signal.aborted||attempt!==joinAttempt){reservation?.leave();return;}
      if(reservation){
        seat=reservation;
        watchSeat(seat);
        preferredFleet=seat.fleet;
        history.replaceState(history.state,'',joinRoomLink(url,roomName,preferredFleet));
      }
      const label=namedRoom?.name??(seat||preferredFleet>1?roomName+' · Fleet '+preferredFleet:roomName);
      const channel=namedRoom?.channel??seat?.channel??(roomName===publicRoom?publicChannel(preferredFleet):roomName);
      if(privateRoom(roomName)&&!namedRoom?.channel)throw Error('Enter the server password from the main menu.');
      await remote.join(transport,label,{
        network,servers:reservation?.servers,locked:privateRoom(roomName)&&!namedRoom?.host,
        signal,isCurrent:()=>attempt===joinAttempt
      },channel);
      if(signal.aborted||attempt!==joinAttempt)return;
      advertiseFleet();
      restoreNpcRoster();
      $('invite').hidden=false;
    }catch(error){
      if(signal.aborted||attempt!==joinAttempt)return;
      leaveFleet();
      multiplayerButton.setAttribute('aria-pressed','false');
      updatePlayback();
      $('online').textContent=error.message==='Fleet full'?'Fleet full. Choose another fleet.':'Unable to join';
      console.error(error);
    }
  }
  const connectionDetails=$('fleetDiagnostics'),connectionOutput=$('fleetConnectionDetails');
  let diagnosticsPending=false;
  function bandwidthLines(sample){
    if(!sample)return [];
    const {seconds,webRTC,local,actions}=sample;
    const rate=bytes=>(bytes/(1000*seconds)).toFixed(2)+' kB/s';
    const totals=({sent,received})=>'↑ '+rate(sent)+' · ↓ '+rate(received);
    return ['Gameplay payload · last '+seconds.toFixed(1)+' s','WebRTC '+totals(webRTC),
      ...(local.sent||local.received?['Local tabs '+totals(local)]:[]),
      ...actions.slice(0,6).map(row=>row.name+' · '+totals(row)+' · '+
        ((row.sentMessages+row.receivedMessages)/seconds).toFixed(1)+' msg/s')];
  }
  const showMs=value=>Number.isFinite(value)?Math.round(value)+' ms':'—';
  function peerConnectionLines({name,transport,latencyMs,distanceM,nearby,pose,motion}){
    const overview=name+' · '+transport+(latencyMs===undefined?'':' · '+showMs(latencyMs))+
      (distanceM===undefined?'':' · '+Math.round(distanceM)+' m');
    const lines=[overview];
    if(pose){
      const deadlines=pose.pendingSlots?' · '+pose.pendingSlots+' overdue now':'';
      lines.push('  '+(nearby?'Nearby pose':'Pose')+' · latest '+showMs(pose.lastPacketMs)+' ago · p95 gap '+showMs(pose.p95IntervalMs),
        '  '+pose.missedSlots+' missed receive slots'+deadlines+
        (pose.heldFrames===undefined?'':' · '+pose.heldFrames+' held frames'));
    }
    if(motion){
      if(motion.packetIntervals)lines.push('  Last 10 s · '+motion.packetIntervals+' packet intervals · '+
        motion.sendHz.toFixed(2)+' Hz · p95 arrival '+showMs(motion.p95ArrivalMs)+' · p95 jitter '+motion.p95JitterMs.toFixed(1)+' ms');
      if(motion.renderIntervals)lines.push('  '+motion.heldIntervals+'/'+motion.renderIntervals+' held draw intervals · p95 pose jump '+
        (motion.p95JumpM*100).toFixed(1)+' cm · '+motion.p95AngleRad.toFixed(3)+' rad');
    }
    return lines;
  }
  async function showConnectionDetails(){
    remote.measureBandwidth(connectionDetails.open);
    if(!connectionDetails.open||diagnosticsPending)return;
    diagnosticsPending=true;
    try{
      const summary=await remote.diagnostics();
      connectionOutput.textContent=summary?[
        summary.discovered+' discovered · '+summary.paths.length+' connected',
        'Signaling '+summary.relays.filter(relay=>relay.open).length+'/'+summary.relays.length+' reachable',
        'TURN '+summary.turn,
        'Pose send · '+summary.poses.periodMs+' ms cadence · '+summary.poses.missed+
          ' missed slots · p95 dispatch delay '+showMs(summary.poses.p95LateMs),
        summary.poseBackpressureDrops?'Busy WebRTC links skipped '+summary.poseBackpressureDrops+' pose sends':'',
        ...summary.paths.flatMap(peerConnectionLines),
        summary.failure,...bandwidthLines(summary.bandwidth)
      ].filter(Boolean).join('\n'):'Offline';
    }finally{diagnosticsPending=false;}
  }
  on(connectionDetails,'toggle',showConnectionDetails);
  const diagnosticsTimer=setInterval(showConnectionDetails,2000);
  cleanup(()=>clearInterval(diagnosticsTimer));
  on(fleetNetworkChanges,'change',()=>{
    if(multiplayerButton.getAttribute('aria-pressed')==='true'){
      void multiplayer(false);
      void multiplayer(true);
    }
  });
  roomField.onchange=()=>{
    if(namedRoom){
      const name=roomField.value.trim();
      if(!validRoomName(name)){
        roomField.setCustomValidity('Choose a different server name.');roomField.reportValidity();
        roomField.value=namedRoom.name;return;
      }
      roomField.setCustomValidity('');
      namedRoom.name=roomField.value=name;
      url.searchParams.set('fleetName',name);
      history.replaceState(history.state,'',url);
      advertiseFleet();
      return;
    }
    if(roomField.value.trim()&&!validRoomName(roomField.value.trim())){
      roomField.setCustomValidity('Choose a different room name.');roomField.reportValidity();
      roomField.value=roomName;return;
    }
    roomField.setCustomValidity('');
    const next=normalizeRoom(roomField.value);roomField.value=next;
    if(next===roomName)return;
    roomName=next;preferredFleet=1;
    for(const id of ['invite','chatInvite'])$(id).textContent='Copy room link';
    if($('multiplayer').getAttribute('aria-pressed')==='true'){
      leaveFleet();
      history.replaceState(history.state,'',joinRoomLink(url,roomName));
      multiplayer(true);
    }
  };
  roomField.oninput=()=>roomField.setCustomValidity('');
  roomField.addEventListener('keydown',event=>{if(event.key==='Enter'){event.preventDefault();roomField.blur();}});
  $('multiplayer').onclick=()=>{
    const on=$('multiplayer').getAttribute('aria-pressed')!=='true';
    if(on)joinRoomLink(url,roomName,preferredFleet);
    else{
      url.searchParams.delete('room');
      url.searchParams.delete('join');url.searchParams.delete('fleet');url.searchParams.delete('fleetName');preferredFleet=1;
    }
    history.replaceState(history.state,'',url);
    multiplayer(on);
  };
  function showFleetPane(){
    hud.openPanel('settings',true);$('fleetPane').open=true;$('crew').open=true;
    $('fleetPane').scrollIntoView({block:'nearest'});
  }
  function fleetToolbar(){
    const button=$('fleetButton');
    button.textContent=remote.connected?'Fleet · '+(remote.peerCount+1)+'/10':'Invite a friend';
  }
  const fleetStatusObserver=new MutationObserver(fleetToolbar);
  fleetStatusObserver.observe($('online'),{childList:true,subtree:true,characterData:true});
  cleanup(()=>fleetStatusObserver.disconnect());
  $('fleetButton').onclick=async()=>{
    showFleetPane();
    if(remote.connected||multiplayerButton.getAttribute('aria-pressed')==='true')return;
    if(namedRoom){
      history.replaceState(history.state,'',joinRoomLink(url,roomName));
      await multiplayer(true);return;
    }
    // Start an invite-only room in the running world without reloading the local boat. A browser
    // that cannot play multiplayer gets its reason from multiplayer(), before a room name is made.
    if(multiplayerUnavailable()){await multiplayer(true);return;}
    roomName='sail-'+crypto.randomUUID().slice(0,8);roomField.value=roomName;preferredFleet=1;
    history.replaceState(history.state,'',joinRoomLink(url,roomName));
    await multiplayer(true);
    if(!signal.aborted&&remote.connected)await $('showRoomQr').onclick();
  };
  $('mainMenu').onclick=async()=>{
    const online=multiplayerButton.getAttribute('aria-pressed')==='true';
    if(online&&!confirm('Leave fleet and return to the main menu?'))return;
    $('mainMenu').disabled=true;++joinAttempt;
    if(remote.connected&&remote.npc.host)await remote.npc.handoffOnLeave();
    leaveFleet();
    const link=new URL(url);
    for(const key of ['boat','runtime','control','demo','view','room','fleet','fleetName','join'])link.searchParams.delete(key);
    link.searchParams.set('menu',online?'fleet':'solo');
    location.assign(link);
  };
  on(window,'pagehide',event=>{
    if(!event.persisted){lifetime.abort();leaveFleet();}
  });
  on(window,'pageshow',event=>{if(event.persisted){seat?.check();remote.recover();}});
  on(window,'online',()=>{seat?.check();remote.recover();});
  on(document,'visibilitychange',()=>{if(!document.hidden){seat?.check();remote.recover();}});
  for(const id of ['invite','chatInvite'])$(id).onclick=async event=>{
    const button=event.currentTarget,link=roomInviteUrl();
    try{await navigator.clipboard.writeText(link.href);button.textContent='Copied';}
    catch{prompt('Multiplayer room link',link.href);}
  };
  const effectsVolume=$('effectsVolume'),effectsVolumeKey='ocean_web.effectsVolume';
  try{
    const stored=saved?.fields.effectsVolume??localStorage.getItem(effectsVolumeKey);
    if(/^\d{1,3}$/.test(stored)&&Number(stored)<=100)effectsVolume.value=stored;
  }catch{}
  function updateEffectsVolume(){
    $('effectsVolumeText').value=effectsVolume.value+'%';
    audio.setVolume(musicRadio.muted?0:effectsVolume.valueAsNumber/100);
  }
  on(effectsVolume,'input',()=>{
    updateEffectsVolume();
    try{localStorage.setItem(effectsVolumeKey,effectsVolume.value);}catch{}
  });
  let effectsRequested=audio.enabled,effectsRevision=0;
  audio.preloadWater(cat);
  async function syncEffects(){
    const request=++effectsRevision;
    try{
      await audio.setEnabled(effectsRequested&&!document.hidden);
      if(cat)audio.prepareHobieSplash();
    }
    catch(error){
      if(signal.aborted||request!==effectsRevision)return;
      effectsRequested=false;
      if(error.name!=='AbortError'&&error.name!=='NotAllowedError')console.warn('Simulator audio unavailable',error);
    }
  }
  function enableSound(){
    if(effectsRequested)return;
    effectsRequested=true;
    void syncEffects();
  }
  musicRadio.connectEffects(muted=>{
    updateEffectsVolume();
    if(!muted&&navigator.userActivation?.hasBeenActive)enableSound();
  },signal);
  function activateEffects(event){
    if(event.isTrusted&&!musicRadio.muted)enableSound();
  }
  on(document,'click',activateEffects);
  on(document,'keydown',activateEffects);
  on(document,'visibilitychange',()=>{if(effectsRequested)void syncEffects();});
  const audioInterrupted=()=>{
    effectsRequested=false;
    void syncEffects();
  };
  audio.onOutputError=audioInterrupted;
  cleanup(()=>{if(audio.onOutputError===audioInterrupted)audio.onOutputError=undefined;});
  const hemi=new T.HemisphereLight(0xe5f8fb,0x767266,1.8);hemi.position.set(0,0,1);scene.add(hemi);
  const sun=new T.DirectionalLight(0xffe6b4,2.5);sun.position.set(15,10,20);scene.add(sun);
  // Keep the same light layout when switching to the silhouette layer.
  // Changing the light count forces a new shader for each lit material.
  scene.traverse(node=>{if(node.isLight&&node.layers.isEnabled(0))showInLowWaterCapture(node);});
  const makeWater=(T,u)=>wildlifeWater(T,u,undefined,renderer.capabilities.isWebGL2);
  const sprayFactory=motor?planingSpray:cat&&world?pontoonSpray:null;
  ocean=atmosphere(scene,{
    oceanSurface,sun,hasHullWake,waterCaptureLayer,objectDrawRange,
    planing:sprayFactory&&((surface,light)=>sprayFactory(T,scene,surface,waterStreaks,light)),
    cruiserSurface:Boolean(poweredHull),hobieSurface:cat,bowFoamGrid,
    bowLength:motor?cruiserBowLength:8,islandBed:island.userData.bed
  },makeWater,surfaceSpray,
    cruiserBeamGLSL,cruiserHullGLSL,hullGlowLobes);
  const surf=shoreBreakers(T,island.userData.chartTerrain,ocean);
  cleanup(surf.dispose);
  motor?.setSkyReflection(ocean.U.skyMap);
  reflectWhaler(course.committee,ocean.U.skyMap);
  cleanup(()=>ocean.dispose());
  const sea={tile:new Float32Array(1024),wind:Math.hypot(inputs.windEast,inputs.windNorth),tide:0};
  ocean.U.windPeriod.value=windField.get('period');
  const shadows=harborShadows(T,renderer,sun);
  for(const root of [island,shorePad,boat?.group,poweredHull?.group])root?.traverse(markShadowMesh);
  cleanup(shadows.dispose);
  remote.setWakeReception(Boolean(world?.hasPeerWake));
  // Apply rendering budgets without changing solver inputs or peer wake exchange.
  function applyQuality(){
    const preset=oceanProfile(selector.value,mobile);
    profile=oceanProfile(selector.value,mobile,disabledEffects);
    const allowed={reflections:!preset.skipCaptures,refraction:preset.refraction&&!profile.skipCaptures,
      shadows:preset.shadow,spray:preset.spray,breakers:preset.breakers,shafts:preset.shafts};
    for(const input of effectInputs){
      input.disabled=!allowed[input.value];
      input.checked=!input.disabled&&!disabledEffects.includes(input.value);
    }
    $('qualityDescription').textContent=preset.description+' Effects save per preset. Resolution and reflections adapt to frame time.';
    shadows.configure(profile.shadow);
    ocean.setQuality(profile,mobile);
    surf.setEffects(profile);
    reflectionBudget.reset(reflectionCrowded?1:0,profile.skipCaptures?3:profile.refraction?0:2);
    resolution.reset();
  }
  applyQuality();
  for(const input of effectInputs)input.onchange=()=>{
    disabledEffects=disabledEffects.filter(name=>name!==input.value);
    if(!input.checked)disabledEffects.push(input.value);
    try{localStorage.setItem(effectsKey(),disabledEffects.join(','));}catch{}
    applyQuality();resize();
  };
  selector.onchange=()=>{
    disabledEffects=readEffects();
    applyQuality();resize();
    if(url.searchParams.has('quality')){url.searchParams.set('quality',selector.value);history.replaceState(history.state,'',url);}
    try{localStorage.setItem('ocean-render-quality',selector.value);}catch{}
  };
  ocean.update(sea,sea);ocean.U.under.value=0;ocean.U.sunDir.value.copy(sun.position).normalize();
  ocean.U.moonDir.value.set(-.8,-.4,-.5);ocean.U.bearing.value=weatherBearing;
  const rain=stormRain(T,scene,ocean,mobile);
  const caustics=wreckCaustics(T,renderer,ocean);
  const gullWind=new T.Vector2(),gradientSample=new T.Vector2();
  function gullEnvironment(east,north,height){
    const direction=ocean.U.bearing.value,speed=ocean.U.referenceWind.value;
    const wind=[speed*Math.cos(direction),speed*Math.sin(direction)];
    ocean.sampleWind(east,north,gullWind);
    const seaLevel=ocean.sampleSurface(east,north,true);
    const waterSlope=height-seaLevel>.25?[0,0]:[
      (ocean.sampleSurface(east+.18,north,true)-ocean.sampleSurface(east-.18,north,true))/.36,
      (ocean.sampleSurface(east,north+.18,true)-ocean.sampleSurface(east,north-.18,true))/.36];
    // One-metre differences resolve the harbour's gridded wind across a wingspan.
    ocean.sampleWind(east+1,north,gradientSample);
    const dUde=gradientSample.x-gullWind.x,dVde=gradientSample.y-gullWind.y;
    ocean.sampleWind(east,north+1,gradientSample);
    const windGradient=[dUde,gradientSample.x-gullWind.x,dVde,gradientSample.y-gullWind.y];
    return {wind,windGradient,gust:[gullWind.x-wind[0],gullWind.y-wind[1]],seaLevel,waterSlope};
  }
  const whaleDirection=new T.Vector3(),listenerRight=new T.Vector3();
  const impactDrops=waterStreaks(T,scene,'Wave impact spray',3072,true,{sunDir:ocean.U.sunDir,storm:ocean.U.storm});
  cleanup(()=>impactDrops.dispose());
  const presentEntries=waveEntries(camera,audio,ocean.U,impactDrops);
  const launchHull=race.has('committeeContactVertices')?race.get('committeeContactVertices'):null;
  // Standalone and previously built course runtimes lack the ECS event stream.
  const legacyEntries=race.has('impacts.events')?null:legacyWaveEntries(T,race,ocean,motor,tender,boat,cat);
  const wildlifeBed=(east,north)=>harborBed.surfaceHeight(east,north);
  const fishWaterLimits=fishObstacles(wildlifeBed,harborBed,signal);
  const visitors=harborTraffic(T,scene,remote,(x,y)=>ocean.sampleSurface(x,y),(kind,position,strength)=>{
    const relative=position.clone().sub(camera.position),distance=relative.length();
    const pan=relative.normalize().dot(new T.Vector3(1,0,0).applyQuaternion(camera.quaternion));
    audio.wildlife(kind,distance,Math.max(-1,Math.min(1,pan)),camera.position.z<ocean.U.tide.value,strength);
  },caustics,ocean.U.tide,gullEnvironment,signal,()=>npcTraffic?.observations??[],wildlifeBed,fishWaterLimits,sampleActorCurrents,sampleMappedCurrent,npcDiagnostics);
  // These objects are wholly below mean sea level, including their animation ranges.
  const submergedScenery=new T.Group();scene.add(submergedScenery);
  const diveTextures=diveSurfaces(T);cleanup(()=>diveTextures.dispose());
  const diveTexturesReady=diveTextures.load();
  const bottom=island.userData.sand;
  bottom.material.dispose();
  bottom.material=harborTerrainMaterial(T,caustics.uniforms,island.userData.terrainTextures,ocean.U.tide,diveTextures,{
    lightField:ocean.lightField,skyNoiseGLSL:oceanSurface.skyNoiseGLSL
  });
  cleanup(()=>{bottom.geometry.dispose();bottom.material.dispose();});
  const reef=fringingReef(T,submergedScenery,island.userData.chartTerrain,mobile,renderer.capabilities.isWebGL2,signal,visitors.nearbyActors,fishWaterLimits,visitors.fishSchools,()=>collisionToggle.checked);
  cleanup(()=>reef.dispose());
  const reefTexturesReady=reef.preload();
  const cave=abyssCaveScenery(T,submergedScenery,harborBed);
  cleanup(()=>cave.dispose());
  const updateAbyssEncounter=abyssEncounter(T,submergedScenery,signal);
  const updateWreckSites=harborWrecks(submergedScenery,harborBed,signal,T,diveTextures.sand);
  const bedCaster=bottom.clone();bedCaster.position.set(0,0,0);caustics.occluders.add(bedCaster);
  const defaultContactHull={cat},contactHullFields=['stationX','beamHalf','halfSpacing'];
  const committeeFields=['committeeContactVertices','committeeContactFaces','committeeFittingVertices','fittingContactFaces'];
  let collisionPainter,shoreContacts,structureContacts,peerCollisionSamples,contactHull,platformWire,pontoonWire,pontoonLoad,cruiserWire,cruiserWireLoad,cabinWire;
  let localSailRig,localSailRigTime;
  function readLocalSailRig(){
    if(!cat||!model?.has('rigContactCapsules'))return;
    if(model.time!==localSailRigTime){
      localSailRig=readSailContact(model);
      localSailRigTime=model.time;
    }
    return localSailRig;
  }
  if(cat&&boat)cleanup(registerModelContacts(scene,boat.group,{frame:boat.group,center:boat.group.position,radius:10,
    capsules:()=>readLocalSailRig()?.slice(0,rigCapsuleValues),time:()=>model.time}));
  const hasSailRigInput=prefix=>Boolean(cat&&(world?world.hasControl(prefix+'RigCapsules'):model?.has(prefix+'RigCapsules')));
  let boardwalkCollisionDrawn=false;
  let committeeWire,committeeLoad,droneWire,piccardGuards,liftWire;
  const movingForkFrame=new T.Object3D(),forkTranslation=new T.Matrix4();
  function drawLiftColliders(hull){
    if(!hull?.visible||!liftWire)return;
    hull.updateWorldMatrix(true,false);
    collisionPainter.lines(hull,liftWire.fixed,'#e7b06e');
    const level=hull.userData.portLiftLevel??0;
    function moving(lines,dy,dz,roll=0){
      forkTranslation.makeRotationX(roll);
      forkTranslation.setPosition(0,dy,dz);
      movingForkFrame.matrixWorld.multiplyMatrices(hull.matrixWorld,forkTranslation);
      collisionPainter.lines(movingForkFrame,lines,'#ffe175');
    }
    if(liftWire.davit){
      const angle=liftMechanism(level).slew,c=Math.cos(angle),s=Math.sin(angle);
      forkTranslation.makeRotationZ(angle);
      forkTranslation.setPosition(liftX-c*liftX+s*hingeY,hingeY-s*liftX-c*hingeY,0);
      movingForkFrame.matrixWorld.multiplyMatrices(hull.matrixWorld,forkTranslation);
      collisionPainter.lines(movingForkFrame,liftWire.moving,'#ffe175');
    }else if(!liftWire.articulated)moving(liftWire.moving,0,liftWire.travel*level);
  }
  const peerCruisers=new Float64Array(9*14),peerLiftStates=new Float64Array(9*2),peerSubs=new Float64Array(9*14),collisionFrame=new T.Object3D();
  const networkSubPose=new T.Object3D();
  const networkVehiclePose=new T.Object3D();
  const networkPlayerAnchor=new T.Vector3();
  function setCommitteeWire(plant){
    const [vertices,faces,fittings,fittingFaces]=plant.getMany(committeeFields);
    committeeWire=[...hullWires(vertices,faces),...compoundHullWires(fittings,fittingFaces)];
  }
  let poweredHullWire,drawMicroduckCollisions;
  function drawCollisions(diagnosticRenderer){
    for(const duck of localDucks.values()){
      const collision=duck?.subject.userData.microduckCollision;
      if(collision){
        drawMicroduckCollisions??=microduckCollisionOverlay(T);
        drawMicroduckCollisions(diagnosticRenderer,camera,collision);
      }
    }
    if(!collisionPainter){
      collisionPainter=collisionOverlay(T);
      shoreContacts=surfaceCollisionShapes(T,island,course.committee,course.marks);
      structureContacts=subCollisionShapes();
    }
    collisionPainter.begin();
    for(const rig of scene.userData.multibodyCollisionRigs??[]){
      if(!rig.visible)continue;
      rig.updateWorldMatrix(true,true);
      const {walkingHullCount,multibodyHulls,multibodySpheres}=rig.userData;
      if(multibodyHulls&&walkingHullCount===multibodyHulls.length){
        for(const {frame,vertices,radius} of multibodyHulls){
          if(vertices.length===3)collisionPainter.sphere(frame,vertices,radius,'#69e2bb');
          else if(vertices.length===6)collisionPainter.rigCapsules(frame,[...vertices,radius]);
          else collisionPainter.points(frame,vertices,'#69e2bb');
        }
      }else for(const {frame,center,radius} of multibodySpheres??[]){
        collisionPainter.sphere(frame,center,radius,'#69e2bb');
      }
    }
    if(!boardwalkCollisionDrawn){
      if(agibotWalking&&boardwalkContacts){
        const {surface,guards}=boardwalkContacts;
        collisionPainter.staticLines(null,surface.wire,'#a4e5ff');
        collisionPainter.staticIslandObstacles({boxes:[...guards.boards,...guards.posts],caps:guards.ropes});
        boardwalkCollisionDrawn=true;
      }else if(shoreCollisionGeometry){
        collisionPainter.staticLines(null,islandSolidWire(shoreCollisionGeometry.islandStructures),'#a4e5ff');
        collisionPainter.staticIslandObstacles({boxes:[],caps:shoreCollisionGeometry.islandTrunks});
        boardwalkCollisionDrawn=true;
      }else if(microduckWalk){
        collisionPainter.staticLines(null,microduckWalk.wire,'#a4e5ff');
        collisionPainter.staticIslandObstacles(microduckWalk.obstacles);
        boardwalkCollisionDrawn=true;
      }
    }
    islandDress?.colliders(collisionPainter,camera.position);
    if(!contactHull&&model&&contactHullFields.every(name=>model.has(name))){
      const [stations,widths,spacing]=model.getMany(contactHullFields);
      contactHull={cat,stations,widths,spacing};
    }
    if(!cruiserWire){
      const cruiserWorld=motor?world:backgroundCruiserWorld;
      const vertices=cruiserWorld?.get('cruiserContactVertices'),faces=cruiserWorld?.get('cruiserContactFaces');
      if(vertices&&faces){
        cruiserWire=hullWires(vertices,faces);
        const walls=cruiserWorld.get('cabinContactVertices'),triangles=cruiserWorld.get('cabinContactFaces');
        if(walls&&triangles)cabinWire=hullWires(walls,triangles);
      }
    }
    if(packaged&&(!cruiserWire||!piccardGuards)&&!cruiserWireLoad){
      const meshUrl=new URL('./motorboat/collision-mesh.json',import.meta.url);
      meshUrl.search=new URL(import.meta.url).search;
      cruiserWireLoad=fetch(meshUrl,{signal}).then(response=>{
        if(!response.ok)throw Error('Collision mesh HTTP '+response.status);
        return response.json();
      }).then(({vertices,faces,cabinVertices,cabinFaces,piccardGuards:guards,portLift})=>{
        if(portLift)liftWire=portLiftWireframes(portLift);
        piccardGuards=guards;
        cruiserWire=hullWires(vertices,faces);
        if(cabinVertices&&cabinFaces)cabinWire=hullWires(cabinVertices,cabinFaces);
      })
        .catch(error=>{if(!signal.aborted)console.warn('Cruiser collision mesh unavailable',error);});
    }
    drawLiftColliders(motor?.group);
    drawLiftColliders(backgroundCruiser?.group);
    for(const cruiser of remote.cruisers)drawLiftColliders(cruiser.group);
    if(!committeeWire&&!committeeLoad){
      if(committeeFields.every(name=>race.has(name)))setCommitteeWire(race);
      else committeeLoad=loadInstance('Regatta',{}).then(setCommitteeWire)
        .catch(error=>console.warn('Committee collision mesh unavailable',error));
    }
    if(!droneWire&&drone){
      const geometry=drone.contactGeometry();
      if(geometry)droneWire=compoundHullWires(...geometry);
    }
    shoreContacts.draw(collisionPainter,boat?.group,contactHull??defaultContactHull,motor?.group,drone?.group,cruiserWire,committeeWire,droneWire);
    if(poweredHull&&world?.has('contactHull')&&world.has('contactFaces')){
      poweredHullWire??=hullWires(world.get('contactHull'),world.get('contactFaces'));
      poweredHull.group.updateWorldMatrix(true,false);
      collisionPainter.lines(poweredHull.group,poweredHullWire,'#69e2bb');
    }
    if(committeeWire){
      course.flag.updateWorldMatrix(true,false);
      collisionPainter.lines(course.flag,course.flagOutline(),'#9adfe8');
    }
    structureContacts.draw(collisionPainter,sub?.mesh.visible?sub.mesh:null);
    const obstacleRows=sub?.active&&cruiserWire?peerCruisers:motor&&piccardGuards?peerSubs:null;
    function drawGuards(pose){
      for(const [x,y,z,radius] of piccardGuards)collisionPainter.sphere(pose,[x,y,z],radius,'#ffb364');
    }
    if(sub?.active&&peerCruisers[0]&&piccardGuards)drawGuards(sub.mesh);
    if(obstacleRows)for(let i=0;i<obstacleRows.length&&obstacleRows[i];i+=14){
      collisionFrame.position.fromArray(obstacleRows,i+1);
      collisionFrame.quaternion.set(obstacleRows[i+5],obstacleRows[i+6],obstacleRows[i+7],obstacleRows[i+4]);
      collisionFrame.updateMatrixWorld();
      if(motor)drawGuards(collisionFrame);
      else collisionPainter.lines(collisionFrame,cruiserWire,'#69e2bb');
    }
    const vessel=boat?.group??motor?.group;
    const fields=['pontoonContactVertices','pontoonContactFaces'];
    if(!pontoonWire&&!pontoonLoad){
      if(model&&fields.every(name=>model.has(name)))pontoonWire=pontoonWires(...model.getMany(fields));
      else pontoonLoad=loadInstance('Hobie16',{}).then(rig=>{pontoonWire=pontoonWires(...rig.getMany(fields));})
        .catch(error=>console.warn('Pontoon collision mesh unavailable',error));
    }
    drawVesselContacts(T,collisionPainter,vessel,motor?2:Number(cat),peerCollisionSamples,remote.contactTilts,
      npcTraffic?.contacts,npcTraffic?.tilts,pontoonWire,cruiserWire,cabinWire,npcTraffic?.subject);
    if(cat&&boat&&model?.has('platformContactCorners')){
      if(!platformWire){
        const corners=model.get('platformContactCorners');
        platformWire=[];
        for(let i=0;i<corners.length;i+=12){
          for(const [a,b] of [[0,1],[1,2],[2,3],[3,0],[0,2]]){
            platformWire.push(...corners.slice(i+a*3,i+a*3+3),...corners.slice(i+b*3,i+b*3+3));
          }
        }
      }
      collisionPainter.lines(boat.group,platformWire,'#a4e5ff');
    }
    const localRig=readLocalSailRig();
    if(localRig)drawSailContact(collisionPainter,boat?.group,localRig);
    else if(cat&&model?.has('rigCollision'))collisionPainter.rigCapsules(boat.group,model.get('rigCollision'));
    remote.drawRigContacts(collisionPainter,performance.now());
    npcTraffic?.drawRigContacts(collisionPainter);
    if(backgroundCruiser?.group.visible&&cruiserWire){
      collisionPainter.lines(backgroundCruiser.group,cruiserWire,'#69e2bb');
      if(cabinWire)collisionPainter.lines(backgroundCruiser.group,cabinWire,'#69e2bb');
    }
    for(const animal of remote.npc.animals.values()){
      const frame=visitors.cameraSubject(animal.id);
      if(frame)drawAnimalCollision(collisionPainter,frame,animal.kind);
    }
    collisionPainter.render(diagnosticRenderer,camera);
  }
  collisionToggle.onchange=()=>{
    if(collisionToggle.checked)url.searchParams.set('collisions','1');
    else url.searchParams.delete('collisions');
    history.replaceState(history.state,'',url);
  };
  let inertiaPainter;
  function drawInertia(diagnosticRenderer){
    inertiaPainter??=inertiaOverlay(T,group=>inspector?.selection(group));
    inertiaPainter.begin();
    if(boat?.group.visible)inertiaPainter.draw(boat.group,sailingInertia(model,cat));
    if(poweredHull?.group.visible){
      const info=world.get('inertiaState');
      const properties=info?{mass:info[0],moments:info.slice(1,4),center:info.slice(4,7)}:cruiserInertia(world.get);
      inertiaPainter.draw(poweredHull.group,properties);
    }
    if(drone?.group.visible)inertiaPainter.draw(drone.group,drone.inertia());
    if(sub?.mesh.visible){
      if(world)inertiaPainter.draw(sub.mesh,subInertia(name=>world.get('sub.'+name)));
      else inertiaPainter.drawStandaloneSub(sub.mesh);
    }
    for(const animal of remote.npc.animals.values()){
      inertiaPainter.drawWildlife(visitors.cameraSubject(animal.id),animal.kind);
    }
    remote.npc.habitat.gulls.forEach((_,i)=>inertiaPainter.drawWildlife(visitors.cameraSubject('gull-'+(i+1)),'gull'));
    inertiaPainter.render(diagnosticRenderer,camera);
  }
  function playImagingHit(position){
    audio.imagingHit(camera.position.distanceTo(position),camera.position.z<ocean.U.tide.value);
  }
  function imagingDisplay(){return $('cruiserSonarPanel').open||$('cameraDepth').value==='motorHelm';}
  function imagingActive(){
    const nightWatch=ocean.U.sunDir.value.z<0&&(remote.hasPeers||$('sound').getAttribute('aria-pressed')==='true');
    return !cruiserPowerLost&&!animalId&&running&&(imagingDisplay()||nightWatch);
  }
  let lastImagingBeep=-Infinity;
  const chart=motor?cruiserChart($('cruiserChartCanvas'),$('cruiserChartFit'),island.userData.chartTerrain):null;
  const imagingPing=motor?cruiserSonar($('cruiserSonarCanvas'),$('cruiserSonarReturn'),$('cruiserSonarRange'),chart,imagingDisplay,range=>{
    const now=performance.now();
    if(range===null||!imagingActive()||now-lastImagingBeep<imagingBeepInterval(range))return;
    lastImagingBeep=now;playImagingHit(motor.group.position);remote.imagingHit(range,motor.group.position);
  },signal):null;
  const particleLighting=waterParticleLighting(T),sediment=marineSnow(T,scene,mobile,particleLighting);
  cleanup(()=>sediment.dispose());
  const ambientFlow=[.2,.04,0];
  const life=marineLife(T,submergedScenery,renderer.capabilities.isWebGL2,visitors.fish,wreckSites,island.userData.chartTerrain,diveTextures.weed,baitfishMaterial,fishBodies,()=>collisionToggle.checked);
  cleanup(()=>life.dispose());
  collisionToggle.addEventListener('change',()=>life.refreshSchool(),{signal});
  // FogExp2 leaves five percent of object contrast at the visibility distance.
  const visibilityFactor=Math.sqrt(Math.log(20));
  const underwaterFog=new T.FogExp2(0x124759,visibilityFactor/15),cabinWaterFog=new T.FogExp2(0x124759,.48),drawWaterCamera=waterCamera(T,renderer,ocean);
  cleanup(()=>drawWaterCamera.dispose());
  const fpvForward=new T.Vector3(),cabinEye=new T.Vector3(),drawInstruments=firstPersonInstruments($('flightHud'));
  const helmSeat=new T.Vector3(cat ? -1.2 : -.73,0,cat ? .65 : .18),orbitCenter=new T.Vector3();
  const cameraMenu=$('cameraDepth');
  cameraMenu.add(new Option('Free camera','free'));
  cameraMenu.add(new Option('Orbit zoom','planet'));
  const planetViewport=mountPlanetViewport($('planetView'),signal);
  const planetTarget=new T.Vector3(), vehicleEye=new T.Vector3(), vehicleUp=new T.Vector3();
  const vehicleAim=new T.Quaternion(), vehicleOffset=new T.Vector3();
  const planetNavigationControls=planetNavigation(T,camera,$('view'),()=>planetTarget);
  let planetZoom,orbitVehicle,vehicleOrbitBearing;
  let keepPlanetAnchor=false;
  let planetFlight;
  const drawPlanetMarkers=mountPlanetWorldMarkers(T,$('planetView'),signal,(id,world)=>{
    const start=planetZoom??planetRange.initial;
    const island=id==='ocean';
    const arrivals=island?[18000,3300,planetRange.initial]:[250000];
    const ranges=[start,...arrivals.filter(range=>range<start)];
    if(ranges.length===1)return;
    planetFlight={started:performance.now(),ranges,island,page:world.page};
    planetNavigationControls.flyTo(island?worldOrigin:world.geographic);
    keepPlanetAnchor=false;
  });
  function cancelPlanetFlight(){
    planetFlight=undefined;
    planetNavigationControls.cancelFlight();
  }
  function advancePlanetFlight(now){
    if(!planetFlight)return;
    const {started,ranges,island,page}=planetFlight;
    const elapsed=(now-started)/1000;
    const segment=Math.min(ranges.length-2,Math.floor(elapsed/3));
    const fraction=T.MathUtils.smoothstep((elapsed-3*segment)/3,0,1);
    const entity=selectCamera();
    planetNavigationControls.fly(T.MathUtils.smoothstep(elapsed,0,2.5));
    entity.orbit.distance=Math.exp(T.MathUtils.lerp(Math.log(ranges[segment]),Math.log(ranges[segment+1]),fraction));
    if(elapsed>=3*(ranges.length-1)){
      planetFlight=undefined;
      if(!island)location.assign(page);
    }
  }
  const skipperOption=cat?new Option('Skipper','ballast'):null;
  if(skipperOption)cameraMenu.add(skipperOption);
  for(const id of localDucks.keys())cameraMenu.add(new Option(duckLabel(id),id));
  cameraMenu.add(new Option('Beach towel','islandTowel'));
  const islandViewAim=Object.fromEntries(Object.entries(islandViews).map(([id,view])=>[id,new T.Vector3(...view.slice(4))]));
  for(const [id,[label]] of Object.entries(islandViews))cameraMenu.add(new Option(label,id));
  function showSkipperView(show){
    if(skipperOption)skipperOption.hidden=skipperOption.disabled=!show;
  }
  function updateSurveyButton(){
    const button=$('helm'),frame=sub.frame;
    const [east,north]=frame?.position??[sub.mesh.position.x,sub.mesh.position.y];
    const near=wreckSites.reduce((best,next)=>Math.hypot(east-next.east,north-next.north)<
      Math.hypot(east-best.east,north-best.north)?next:best);
    const selected=wreckSites[frame?.surveySite-1];
    const verb=near===selected?(frame.surveyDone?'Restart':'Resume'):'Start';
    const label=sub.manual?verb+' '+near.name+' survey':'Take control';
    if(button.textContent!==label)button.textContent=label;
    button.title=sub.manual?'Inspect '+near.name+' using onboard navigation':'Switch Piccard to manual piloting';
  }
  let running=true,manual=true;
  microduck?.startClock();
  const defaultDistance=motor?11.5:cat?14:5.7;
  const wildlifeDefaults={microduck:{angle:-1.1,tilt:.37,distance:.86},agibot:{angle:-.9,tilt:.38,distance:4.15},diver:{angle:-.8,tilt:.12,distance:3.1},manta:{angle:.35,tilt:.14,distance:7.8},gull:{angle:-1,tilt:.36,distance:3.3},whale:{angle:-1.15,tilt:.20,distance:14},shark:{angle:-1.15,tilt:.12,distance:6}};
  const vehicleViews=new Set(['deck','line','keel']);
  function orbitKey(view){
    if(vehicleViews.has(view)){
      if(sub?.active)return 'sub-'+view;
      if(drone?.active)return 'drone-'+view;
    }
    return view;
  }
  const mounts=new Map([['diverEyes',1],['ballast',2],['fpv',2],['agibot-fpv',1],
    ['droneDown',3],['onboard',1],['islandTowel',1]]);
  for(const [id,[,x,y,z,tx,ty,tz]] of Object.entries(islandViews))mounts.set(id,Math.hypot(tx-x,ty-y,tz-z));
  for(const [id,[p,q]] of Object.entries(cruiserViews))mounts.set(id,Math.hypot(...p.map((v,i)=>v-q[i])));
  function cameraComponents(key){
    if(key==='planet')return {
      mount:{tracked:false,minDistance:planetRange.min,maxDistance:planetRange.max,minTilt:.18,maxTilt:1.4},
      orbit:{angle:-2.15,tilt:.68,distance:planetDistance(url.searchParams.get('range'))},
    };
    const modelView=agibotPreview?.views.get(key);
    if(modelView){
      const components=modelCameraComponents(modelView);
      if(modelView.mode==='orbit')Object.assign(components.mount,{planetZoom:true,maxDistance:planetRange.max});
      return components;
    }
    const view=key.replace(/^(drone|sub)-(?=deck$|line$|keel$)/,'');
    const animal=wildlifeDefaults[view.split('-')[0]];
    const jetty=entryPoint?.id==='jetty'&&Boolean(poweredHull);
    const flying=key==='drone-deck',diving=key.startsWith('sub-');
    const orbit=animal?{...animal}:{
      angle:flying?Math.PI-.18:diving?Math.PI-.48:jetty?-2.1:-.8,
      tilt:view==='keel'?-.9:diving?.32:jetty?.225:.16,
      distance:jetty?15.4:defaultDistance
    };
    const planetZoom=view==='deck';
    const mount={tracked:mounts.has(view),range:mounts.get(view)??orbit.distance,freeFlight:view==='free',
      relative:view.startsWith('npc-'),waterline:view==='line',maxTilt:flying?Math.PI/2:1.4,
      minDistance:view.startsWith('microduck')?.29:2,maxDistance:planetZoom?planetRange.max:animal?45:22,planetZoom};
    return {mount,orbit};
  }
  const cameras=cameraSystem(T,camera,cameraComponents),cameraKeys=cameras.keys;
  const modelCameraView=()=>agibotPreview?.views.get(cameraMenu.value==='deck'&&agibotWalking?'agibot':cameraMenu.value);
  const selectedCameraId=()=>modelCameraView()?.id??orbitKey(cameraMenu.value);
  const selectCamera=()=>cameras.select(selectedCameraId());
  const usesPlanetGestures=()=>cameraMenu.value==='planet'||Boolean(orbitVehicle&&planetZoom>=planetRange.initial);
  function resetPlanetOrbit(){
    cancelPlanetFlight();
    planetNavigationControls.reset();
    planetZoom=orbitVehicle=vehicleOrbitBearing=undefined;
    keepPlanetAnchor=false;
  }
  const followPosition=new T.Vector3(),followAverage=new T.Vector3(),followTarget=new T.Vector3();
  let followedSubject,followTime,followView;
  function wildlifeOrbitTarget(subject,now){
    const position=subject.position,dt=(now-followTime)/1000;
    if(subject!==followedSubject||!running||!(dt>0&&dt<.35)||followPosition.distanceToSquared(position)>25){
      followPosition.copy(position);followAverage.copy(position);
    }else{
      // A second moving average estimates the lag of the first on a steady course.
      const blend=-Math.expm1(-dt/.12);
      followPosition.lerp(position,blend);
      followAverage.lerp(followPosition,blend);
    }
    followedSubject=subject;followTime=now;
    return followTarget.copy(followPosition).multiplyScalar(2).sub(followAverage);
  }
  const maskRim=$('diverMaskRim');
  cleanup(()=>{maskRim.setAttribute('hidden','');});
  const eyeOrientation=new T.Quaternion(),eyeDirection=new T.Vector3();
  const freeCameraView=()=>cameraMenu.value==='free';
  const viewport=$('view'),pointers=new Map();
  const cabinRay=new T.Raycaster(),cabinPointer=new T.Vector2();
  const clickSlop=e=>!cabinView.hidden&&e.pointerType!=='mouse'?12:5;
  function pickCabinControl(event){
    const boat=motor??tender;
    if(!boat||animalId)return false;
    const view=cameraMenu.value,below=view==='motorCabin';
    if(!below&&!['deck','motorHelm','motorCockpit'].includes(view))return false;
    const rect=viewport.getBoundingClientRect();
    cabinPointer.set(2*(event.clientX-rect.left)/rect.width-1,1-2*(event.clientY-rect.top)/rect.height);
    cabinRay.setFromCamera(cabinPointer,camera);
    const objects=below?motor.cabinObjects:boat.deckObjects;
    let chosen,nearest=Infinity;
    for(const [name,object] of objects){
      const hit=cabinRay.intersectObject(object,true)[0];
      if(hit&&hit.distance<nearest){nearest=hit.distance;chosen=name;}
    }
    if(!chosen)return false;
    const solid=cabinRay.intersectObject(boat.group,true).find(hit=>
      hit.object.visible&&hit.object.material?.opacity>.45);
    if(solid&&solid.distance+.015<nearest)return false;
    if(chosen==='light')toggleCabinLight();
    else if(chosen==='radio')toggleRadio();
    else if(chosen==='cabin')goBelowDeck();
    else if(chosen==='windshield')motor.toggleWindshield();
    else if(chosen==='anchor')toggleAnchor();
    else if(chosen==='bilge')bilgeSwitch.click();
    else if(chosen==='search')$('searchLamp').click();
    else if(chosen==='underwater')$('keelLamp').click();
    else if(chosen==='wipers'&&world.hasWiper)wiperSwitch.click();
    return true;
  }
  viewport.onpointerdown=e=>{
    if(usesPlanetGestures()&&e.pointerType==='mouse'){
      if(e.button<0||e.button>2)return;
      e.preventDefault();
      cancelPlanetFlight();
      selectCamera();
      if(e.button===1)planetNavigationControls.clear();
      else planetNavigationControls.begin(e.clientX,e.clientY,planetZoom??planetRange.initial);
      keepPlanetAnchor=e.button===2;
      pointers.set(e.pointerId,[e.clientX,e.clientY,false,e.clientX,e.clientY,true,e.button]);
      viewport.setPointerCapture(e.pointerId);
      return;
    }
    const pan=e.pointerType==='mouse'&&e.button===2;
    if(e.pointerType==='mouse'&&e.button!==0&&!pan)return;
    if(pan)e.preventDefault();
    selectCamera();
    const multiTouch=pointers.size>0;
    for(const point of pointers.values())point[5]=true;
    pointers.set(e.pointerId,[e.clientX,e.clientY,pan,e.clientX,e.clientY,multiTouch]);
    viewport.setPointerCapture(e.pointerId);
  };
  viewport.onpointermove=e=>{
    const previous=pointers.get(e.pointerId);
    if(!previous)return;
    const [x,y,pan]=previous;
    previous[0]=e.clientX;previous[1]=e.clientY;
    selectCamera();
    if(previous[6]!==undefined){
      const dx=e.clientX-x,dy=e.clientY-y;
      const button=previous[6];
      if(button===0)planetNavigationControls.drag(e.clientX,e.clientY);
      else if(button===1)cameras.turn(dx*.008,dy*.006);
      else{
        cameras.turn(dx*.008,0);
        cameras.zoom(Math.exp(dy*.012));
      }
      return;
    }
    if(pan){cameras.pan(e.clientX-x,e.clientY-y,viewport.clientHeight);return;}
    if(pointers.size===2){
      const [otherX,otherY]=[...pointers.values()].find(point=>point!==previous);
      const before=Math.hypot(x-otherX,y-otherY),after=Math.hypot(e.clientX-otherX,e.clientY-otherY);
      cameras.pan(.5*(e.clientX-x),.5*(e.clientY-y),viewport.clientHeight);
      if(before>0&&after>0)cameras.zoom(before/after);
      return;
    }
    if(pointers.size!==1)return;
    if(!cabinView.hidden&&!previous[5]&&Math.hypot(e.clientX-previous[3],e.clientY-previous[4])<clickSlop(e))return;
    previous[5]=true;
    const dx=(e.clientX-x)*.008,dy=(e.clientY-y)*.006;
    cameras.turn(dx,dy);
  };
  viewport.oncontextmenu=e=>e.preventDefault();
  viewport.onlostpointercapture=e=>{
    if(usesPlanetGestures()&&!keepPlanetAnchor)planetNavigationControls.clear();
    pointers.delete(e.pointerId);
  };
  viewport.onpointercancel=viewport.onlostpointercapture;
  viewport.onpointerup=e=>{
    const point=pointers.get(e.pointerId);
    if(point?.[6]!==undefined){
      if(!keepPlanetAnchor)planetNavigationControls.clear();
      pointers.delete(e.pointerId);
      return;
    }
    if(point&&!point[2]&&pointers.size===1&&
        (cabinView.hidden||!point[5])&&Math.hypot(e.clientX-point[3],e.clientY-point[4])<clickSlop(e))pickCabinControl(e);
    pointers.delete(e.pointerId);
  };
  viewport.onwheel=e=>{
    e.preventDefault();
    const delta=e.deltaY*(e.deltaMode===1?16:e.deltaMode===2?viewport.clientHeight:1);
    selectCamera();
    if(usesPlanetGestures()){
      cancelPlanetFlight();
      planetNavigationControls.begin(e.clientX,e.clientY,planetZoom??planetRange.initial);
      keepPlanetAnchor=true;
    }
    cameras.zoom(Math.exp(delta*.0015));
  };
  cameraMenu.onchange=()=>{pointers.clear();resetPlanetOrbit();selectCamera();refreshCabinControls();refreshTakeover();};
  function recenterView(){
    pointers.clear();
    resetPlanetOrbit();
    cameras.reset(selectedCameraId());
    viewport.focus({preventScroll:true});
  }
  $('recenterView').onclick=recenterView;
  let moveBallast,moveDeckTrim,adoptManualSails,applyDeckRules,applyCrewRule;
  const deckTrimKeys={
    KeyT:['mainCar',1],KeyG:['mainCar',-1],
    KeyQ:['jibCar',-1],KeyE:['jibCar',1]
  };
  if(cat){
    const marker=$('showBallastMarker');
    try{marker.checked=saved?.fields.showBallastMarker??(localStorage.getItem('ocean-ballast-marker')!=='off');}catch{}
    boat.setBallastVisible(marker.checked);
    marker.onchange=()=>{
      boat.setBallastVisible(marker.checked);
      try{localStorage.setItem('ocean-ballast-marker',marker.checked?'on':'off');}catch{}
    };
    const tackAssist=$('jibTackAssist');
    try{tackAssist.checked=saved?.fields.jibTackAssist??(localStorage.getItem('ocean-jib-tack-assist')!=='off');}catch{}
    model.set('manualJibAssist',Number(tackAssist.checked&&roomAllowsSails));
    tackAssist.onchange=()=>{
      model.set('manualJibAssist',Number(tackAssist.checked&&roomAllowsSails));
      try{localStorage.setItem('ocean-jib-tack-assist',tackAssist.checked?'on':'off');}catch{}
    };
    const reach=world&&!model.has('ballastTrapezeReach')?0:Math.round(100*model.get('ballastTrapezeReach'));
    if(reach>0){
      $('ballY').min=-reach;
      $('ballY').max=reach;
    }
    // The fore-aft slider reads forward to the right (cm forward of centre); the port-starboard one, starboard to the right.
    const trim=()=>{
      const auto=$('autoTrim').checked&&roomAllowsCrew;
      const x=$('ballX').valueAsNumber,y=$('ballY').valueAsNumber;
      $('ballXValue').value=auto?'Auto':positionText(x,'forward','aft');
      $('ballYValue').value=auto?'Auto':positionText(y,'starboard','port');
      model.set('ballastManual',Number(!auto));
      model.set('ballastCmdX',x/100);
      model.set('ballastCmdY',-y/100);
    };
    $('autoTrim').oninput=trim;
    // When the race host forbids automatic crew weight, the crew stay where they are and the player trims them.
    // The choice is kept (as the travelers' and jib's are) and comes back if the host allows it again.
    applyCrewRule=()=>{
      const autoTrim=$('autoTrim');
      autoTrim.disabled=!roomAllowsCrew;
      if(!roomAllowsCrew&&autoTrim.checked){
        $('ballX').value=Math.round(100*model.get('ballastX'));
        $('ballY').value=Math.round(-100*model.get('ballastY'));
      }
      trim();
    };
    applyCrewRule();
    // Trimming by hand takes over from automatic crew weight, except while the host forbids it: then the sliders
    // already hold the crew's place, and the choice of automatic is kept for when it is allowed again.
    for(const id of ['ballX','ballY'])$(id).oninput=()=>{
      if($('autoTrim').checked&&roomAllowsCrew){
        const other=id==='ballX'?'ballY':'ballX';
        $(other).value=Math.round(other==='ballX'?100*model.get('ballastX'):-100*model.get('ballastY'));
        $('autoTrim').checked=false;
      }
      trim();
    };
    trim();
    moveBallast=(code,gain)=>{
      const foreAft=$('ballX'),athwartships=$('ballY');
      if($('autoTrim').checked&&roomAllowsCrew){
        const [x,y]=model.getMany(['ballastX','ballastY']);
        foreAft.value=Math.round(100*x);
        athwartships.value=Math.round(-100*y);
        $('autoTrim').checked=false;
      }
      const slider=code==='ArrowUp'||code==='ArrowDown'?foreAft:athwartships;
      const direction=code==='ArrowDown'||code==='ArrowLeft'?-1:1;
      slider.value=slider.valueAsNumber+direction*5*gain;
      trim();
    };
    const autoDeck=$('autoDeck'),autoJib=$('autoJib'),main=$('mainCar'),jib=$('jibCar'),sheet=$('jibSheet');
    let previousJibSide=0;
    const automaticTravelers=()=>autoDeck.checked&&roomAllowsSails;
    const automaticJib=()=>autoJib.checked&&roomAllowsSails;
    const jibSide=()=>model.has('jibWorkingSide')?-Math.sign(model.get('jibWorkingSide')):Math.sign(Math.sin(model.get('vane')));
    function deck(){
      const auto=automaticTravelers();
      model.set('deckManual',Number(!auto));
      for(const [id,input] of [['mainCar','mainCarInput'],['jibCar','jibCarInput']]){
        const value=$(id).valueAsNumber;
        $(id+'Value').value=auto?'Auto':id==='jibCar'?value+' cm outboard':value+'% eased';
        model.set(input,value/100);
      }
      const command=sheet.valueAsNumber;
      if(command)previousJibSide=Math.sign(command);
      $('jibSheetValue').value=automaticJib()?'Auto':command?Math.abs(command)+'% '+(command<0?'port':'starboard'):'Slack';
      if(hasSignedJib)model.set('jibSheetCommand',automaticJib()?2:command/100);
    }
    function takeOverDeck(){
      main.value=hasTraveler?Math.round(model.get('travelerEase')*100):0;
      jib.value=Math.round(model.get('jibCar')*100);
    }
    function takeOverJib(){
      sheet.value=Math.round(100*(jibSide()||1)*(1-model.get('jibSheet')));
    }
    adoptManualSails=()=>{
      if(automaticTravelers())takeOverDeck();
      if(automaticJib())takeOverJib();
    };
    applyDeckRules=()=>{
      autoDeck.disabled=!roomAllowsSails;
      autoJib.disabled=!roomAllowsSails||!hasSignedJib;
      tackAssist.disabled=!roomAllowsSails;
      sheet.disabled=!hasSignedJib;
      model.set('manualJibAssist',Number(tackAssist.checked&&roomAllowsSails));
      deck();
    };
    for(const id of ['mainCar','jibCar'])$(id).oninput=()=>{
      const value=$(id).value;
      if(automaticTravelers()){takeOverDeck();$(id).value=value;}
      autoDeck.checked=false;deck();
    };
    sheet.oninput=()=>{autoJib.checked=false;deck();};
    autoDeck.oninput=()=>{if(!autoDeck.checked)takeOverDeck();deck();};
    autoJib.oninput=()=>{if(!autoJib.checked)takeOverJib();deck();};
    applyDeckRules();
    moveDeckTrim=(code,gain=1)=>{
      if(code==='KeyR'||code==='KeyF'){
        if(!hasSignedJib)return;
        if(automaticJib())takeOverJib();
        const value=sheet.valueAsNumber,direction=Math.sign(value)||previousJibSide||jibSide()||1;
        sheet.value=direction*Math.max(0,Math.abs(value)+(code==='KeyR'?-5:5)*gain);
        sheet.oninput();
      }else if(code==='KeyC'){
        main.value=main.max;main.oninput();
      }else{
        const [id,direction]=deckTrimKeys[code],slider=$(id);
        if(automaticTravelers())takeOverDeck();
        autoDeck.checked=false;
        slider.value=slider.valueAsNumber+direction*5*gain;
        deck();
      }
    };
    $('easeTraveler').onclick=()=>moveDeckTrim('KeyC');
  }
  const updateSeaReport=seaReport($('seaReport'));
  let nextReport=-Infinity;
  function applySea(){
    const sea=$('seaState');
    if(world)world.set('seaState',Number(sea.value));
    else{
      const [amplitude,waveNumber,frequency]=model.getMany(['swellPresetAmplitudes','swellPresetWaveNumbers','swellPresetFrequencies'])
        .map(values=>values[sea.selectedIndex]);
      model.set('swellAmplitude',amplitude);
      model.set('swellK',waveNumber);model.set('swellOmega',frequency);
      race.set('swellK',waveNumber);race.set('swellOmega',frequency);
    }
    ocean.U.rippleScale.value=sea.value===longSwell?.55:1;
  }
  applySea();
  $('seaState').onchange=()=>{applySea();remote.changeWeather('sea',$('seaState').value);};
  $('storm').onchange=()=>remote.changeWeather('storm',$('storm').checked);
  $('sky').onchange=()=>remote.changeWeather('sky',$('sky').value);
  const keys=new Set();let drone;
  $('subSensors').open=hud.enabled('subSensors');
  const sub=subAssets ? subAssets[0].submarine(T,scene,world,signal,particleLighting,subStart) : null;
  const lampPass=underwaterLamp(T,renderer,caustics,ocean,hullGlowLobes);
  cleanup(()=>lampPass.dispose());
  const submergedLights=[],glowingHulls=[],lampScores=new WeakMap(),lampPosition=new T.Vector3(),beamDirection=new T.Vector3();
  const viewDirection=new T.Vector3(),aimPoint=new T.Vector3();
  function collectLight(light,eye){
    if(!light.visible||light.intensity<=0||light.userData.diffuseHullOnly)return;
    light.getWorldPosition(lampPosition);
    const range=light.distance,distance=lampPosition.distanceTo(eye.position);
    if(distance>range+45)return;
    // Estimate overlap in the water ahead of the lens, including off-axis emitters
    // which illuminate the view from the side. Keep the five strongest contributors.
    light.target.getWorldPosition(beamDirection).sub(lampPosition).normalize();
    let score=0;
    for(const interval of [.8,3,7]){
      aimPoint.copy(eye.position).addScaledVector(viewDirection,interval).sub(lampPosition);
      const along=aimPoint.dot(beamDirection);
      const miss=aimPoint.addScaledVector(beamDirection,-along).length();
      const width=.5+Math.max(0,along)*Math.tan(light.angle);
      const outside=Math.max(0,miss-width)+Math.max(0,-along,along-range);
      score+=light.intensity/((1+outside*outside*12)*(1+Math.max(0,along)**2));
    }
    lampScores.set(light,score);
    submergedLights.push(light);
  }
  function addHullLights(cruiser,eye){
    if(cruiser.underwaterLamps[0].intensity<=0)return;
    if(glowingHulls.length<5&&cruiser.group.position.distanceToSquared(eye.position)<42*42)glowingHulls.push(cruiser.group);
    for(const light of cruiser.underwaterLamps)collectLight(light,eye);
  }
  const abyssFogDensity=visibilityFactor/10;
  const deepFog=new T.FogExp2(0x020815,abyssFogDensity),midwaterTint=new T.Color(0x086783),abyssTint=new T.Color(0x020815);
  const nightFog=new T.FogExp2(0x061422),nightWaterTint=nightFog.color.clone();
  const skyAmbient=hemi.color.clone(),groundAmbient=hemi.groundColor.clone();
  const waterAmbient=new T.Color(0xa3e7fa),bedAmbient=new T.Color(0x24414a);
  const directColor=new T.Color(),waterFilter=new T.Color();
  function renderBelow(world,eye,thumbnail=false,pictureSize){
    if(eye.position.z<ocean.U.tide.value||sub?.active)diveTextures.load();
    submergedLights.length=0;glowingHulls.length=0;
    eye.getWorldDirection(viewDirection);
    if(sub?.mesh.visible)for(const light of piccardLamps)collectLight(light,eye);
    if(motor)addHullLights(motor,eye);
    if(backgroundCruiser?.group.visible)addHullLights(backgroundCruiser,eye);
    if(remoteEncounterCruiser?.group.visible)addHullLights(remoteEncounterCruiser,eye);
    for(const light of remote.lamps)collectLight(light,eye);
    for(const cruiser of remote.cruisers)addHullLights(cruiser,eye);
    if(submergedLights.length>5)submergedLights.sort((a,b)=>lampScores.get(b)-lampScores.get(a));
    const view=$('cameraDepth').value;
    const onboard=thumbnail||view==='onboard'||Boolean(motor&&Object.hasOwn(cruiserUnderwaterViews,view));
    const exposure=onboard?Math.floor(ocean.U.tm.value*24)%1024:-1;
    ocean.renderThroughAir(renderer,eye,thumbnail,()=>{
      const depth=Math.max(0,ocean.U.tide.value-eye.position.z);
      const naturalTransmission=Math.exp(-.085*depth);
      const twilight=T.MathUtils.smoothstep(ocean.U.sunDir.value.z,-.10,.025);
      const ambientTransmission=naturalTransmission*T.MathUtils.lerp(.12,1,twilight);
      const skyFill=hemi.intensity,direct=sun.intensity,flux=caustics.uniforms.sunStrength.value;
      const previousFog=world.fog,previousBackground=world.background;
      if(previousFog&&previousFog!==cabinWaterFog){
        deepFog.color.copy(abyssTint).lerp(midwaterTint,naturalTransmission);
        deepFog.density=T.MathUtils.lerp(abyssFogDensity,underwaterFog.density,naturalTransmission);
        world.fog=deepFog;world.background=deepFog.color;
      }
      if(world.fog&&twilight<1){
        nightFog.density=world.fog.density;
        nightFog.color.copy(nightWaterTint).multiplyScalar(Math.exp(-.045*depth)).lerp(world.fog.color,twilight);
        world.fog=nightFog;world.background=nightFog.color;
      }
      ocean.U.underwaterFogDensity.value=world.fog?.density??0;
      if(world.fog)ocean.U.underwaterFogColor.value.copy(world.fog.color);
      particleLighting.update(submergedLights,ambientTransmission*Math.min(1,hemi.intensity));
      const immersed=1-Math.exp(-.30*depth);
      hemi.color.copy(skyAmbient).lerp(waterAmbient,immersed);
      hemi.groundColor.copy(groundAmbient).lerp(bedAmbient,immersed);
      hemi.intensity*=ambientTransmission;
      directColor.copy(sun.color);
      sun.color.multiply(waterFilter.setRGB(Math.exp(-.072*depth),Math.exp(-.018*depth),1));
      sun.intensity*=naturalTransmission*(ocean.U.sunDir.value.z>0?1:0);
      caustics.uniforms.sunStrength.value*=previousFog===cabinWaterFog?0:naturalTransmission;
      try{lampPass(world,eye,profile,submergedLights,exposure,thumbnail,glowingHulls,pictureSize);}
      finally{
        hemi.color.copy(skyAmbient);hemi.groundColor.copy(groundAmbient);
        sun.color.copy(directColor);
        hemi.intensity=skyFill;sun.intensity=direct;caustics.uniforms.sunStrength.value=flux;
        world.fog=previousFog;world.background=previousBackground;
      }
    });
  }
  const loads=loadVectors(T,scene,$('view'),$('loadProbe'),signal);
  const drawForces=forceDisplay(T,scene,sub?.mesh,boat?.group,cat,model,loads.load);
  $('showCompass').setAttribute('aria-pressed',String(hud.enabled('compass-'+selectedRole,true)));
  const covarianceOutput=$('droneCovariance'),showCovariance=$('showDroneCovariance');
  function covarianceVisibility(){
    const enabled=Boolean(drone?.active&&drone.hasNavigation&&!animalId);
    $('droneCovarianceLabel').hidden=!enabled;
    covarianceOutput.hidden=!enabled||!showCovariance.checked;
  }
  showCovariance.onchange=covarianceVisibility;
  $('sonarMap').onchange=()=>{if(sub)sub.mapVisible=$('sonarMap').checked;};
  on($('openModelTraining'),'click',()=>{
    keys.clear();keyboard.clear();analog.clear();
    const target=$('controlTarget').value;
    trainer.open(animalId?animalKind():vehicleForRole(target,cat)?.id);
  });
  controlledSwimmer=()=>{
    if(!ownsAnimal()||animalKind()!=='diver')return;
    const id=animalId;
    return {
      weights:()=>remote.npc.animals.get(id)?.swimWeights,
      apply(weights){
        if(animalId!==id||!ownsAnimal()||animalKind()!=='diver')return false;
        remote.npc.diverMode(id,false,true,weights);
        return true;
      }
    };
  };
  const showForces=$('showForces');
  if(saved?.toggles?.showForces===true && saved?.fields?.showForces===undefined)showForces.checked=true;
  showForces.onchange=()=>{
    $('loadLegend').hidden=!showForces.checked;
    world?.setLoadInspection?.(showForces.checked);
    if(sub)sub.inspectLoads=showForces.checked;
  };
  showForces.onchange();
  $('showCompass').onclick=()=>{
    const id='showCompass';
    const enabled=$(id).getAttribute('aria-pressed')!=='true';
    $(id).setAttribute('aria-pressed',String(enabled));
    if(id==='showCompass'){$('dial').hidden=!enabled;hud.save('compass-'+selectedRole,enabled);}
  };
  const piccardLamps=sub?['Survey lamp','Starboard survey lamp'].map(name=>sub.mesh.getObjectByName(name)):[];
  const lamp=piccardLamps[0];
  const lampButton=$('subLamp');
  let lastPreview=-Infinity;
  function toggleLamp(){
    if(!sub?.active||sub.breached)return;
    const enabled=!lamp.visible;
    for(const light of piccardLamps){
      light.visible=enabled;
      sub.mesh.getObjectByName(light.name+' lens').visible=enabled;
    }
    lampButton.setAttribute('aria-pressed',String(lamp.visible));
    lastPreview=-Infinity;
  }
  let displayedBreach;
  function updateSubPower(){
    if(!sub?.active||displayedBreach===sub.breached)return;
    displayedBreach=sub.breached;
    lampButton.disabled=displayedBreach;
    $('subSensors').hidden=displayedBreach;
    $('subOptical').hidden=displayedBreach;
    if(displayedBreach){
      for(const light of piccardLamps){
        light.visible=false;
        sub.mesh.getObjectByName(light.name+' lens').visible=false;
      }
      lampButton.setAttribute('aria-pressed','false');
    }
  }
  lampButton.onclick=toggleLamp;
  $('lampCenter').onclick=()=>{$('lampYaw').value=0;$('lampTilt').value=-12;$('view').focus();};
  $('openCamera').onclick=()=>{
    const view=$('echoCamera').value;
    if(view==='all')return;
    $('cameraDepth').value=view;$('cameraDepth').dispatchEvent(new Event('change'));$('view').focus();
  };
  $('echoCamera').onchange=()=>{
    const view=$('echoCamera').value;
    for(const feed of $('cruiserCameras').querySelectorAll('canvas'))feed.parentElement.hidden=view!=='all'&&feed.dataset.camera!==view;
    $('openCamera').disabled=view==='all';
  };
  $('cameraKeelLamp').checked=$('keelLamp').checked;
  $('cameraKeelLamp').onchange=()=>$('keelLamp').click();
  $('keelLamp').addEventListener('change',()=>{$('cameraKeelLamp').checked=$('keelLamp').checked;});
  const aimKeys={ArrowLeft:['lampYaw',4],ArrowRight:['lampYaw',-4],ArrowUp:['lampTilt',3],ArrowDown:['lampTilt',-3]};
  on(window,'keydown',e=>{
    if(e.altKey||e.metaKey||e.target.isContentEditable||e.target.tagName==='TEXTAREA'||
        (e.target.tagName==='INPUT'&&!['checkbox','range','button'].includes(e.target.type)))return;
    const formControl=['INPUT','SELECT','BUTTON','SUMMARY'].includes(e.target.tagName);
    if(motor&&!animalId&&!formControl&&!freeCameraView()&&Object.hasOwn(aimKeys,e.code)){
      const [id,delta]=aimKeys[e.code],slider=$(id);
      slider.value=slider.valueAsNumber+delta*controlGain({fast:e.shiftKey,fine:e.ctrlKey});
      slider.dispatchEvent(new Event('input',{bubbles:true}));e.preventDefault();
    }
  });
  const sensorEye=sub && new T.PerspectiveCamera(64,320/238,.0225,objectDrawRange);
  let sensorTarget,sensorPixels,sensorImage,sensorCanvas;
  const gl=renderer.getContext();
  let sensorPack,sensorFence,sensorStamp;
  function discardOpticalRead(){
    if(sensorFence){gl.deleteSync(sensorFence);sensorFence=undefined;}
  }
  cleanup(()=>{
    discardOpticalRead();
    if(sensorPack)gl.deleteBuffer(sensorPack);
    sensorTarget?.dispose();
  });
  const maskCenter=new T.Vector3(),maskAxis=new T.Vector3(),opticalPort=new T.Vector4();
  function addSubWaterMask(group,local){
    if(!group?.visible)return;
    maskCenter.fromArray(piccardPort.center).applyQuaternion(group.quaternion).add(group.position);
    if(local)opticalPort.set(maskCenter.x,maskCenter.y,maskCenter.z,piccardPort.radius);
    // A fully submerged or airborne housing cannot intersect the resolved free surface.
    if(Math.abs(maskCenter.z-ocean.sampleSurface(maskCenter.x,maskCenter.y,true))>2)return;
    const uniforms=ocean.U,i=uniforms.subPortCount.value;
    if(i>=10)return;
    maskCenter.toArray(uniforms.subPorts.value,4*i);uniforms.subPorts.value[4*i+3]=piccardPort.radius;
    maskAxis.set(1,0,0).applyQuaternion(group.quaternion).toArray(uniforms.subForwards.value,3*i);
    uniforms.subPortCount.value++;
  }
  function placeSensor(eye){
    const q=sub.mesh.quaternion;
    eye.position.set(.31,0,.045).applyQuaternion(q).add(sub.mesh.position);
    eye.up.set(0,0,1).applyQuaternion(q);
    eye.lookAt(fpvForward.set(1,0,0).applyQuaternion(q).add(eye.position));
  }
  function placeDroneCamera(eye){
    const {position,quaternion}=drone.group;
    eye.position.set(.20,0,.035).applyQuaternion(quaternion).add(position);
    eye.up.set(0,0,1).applyQuaternion(quaternion);
    eye.lookAt(fpvForward.set(1,0,0).applyQuaternion(quaternion).add(eye.position));
  }
  let downwardSensors,downwardAircraft,landingCueTime=-Infinity,nextLandingTick;
  const groundStation=$('groundStation'),electrodeFrame=$('electrodeFrame');
  const missionReady=Boolean(mode==='flight'&&world?.hasControl('stationUp'));
  let stationAircraft,loadingStationAircraft,stationTime,groundLanding=false;
  let groundPort,groundTime=-Infinity,missionWaypoints=[],missionSequence=0,missionPhase='idle';
  const missionAircraft=()=>stationAircraft??drone;
  const groundControlAvailable=()=>Boolean(microduck||drone?.active);
  function holdGroundMission(){
    if(missionPhase!=='active'&&missionPhase!=='complete')return;
    missionPhase='holding';
    const aircraft=missionAircraft();
    if(groundLanding)aircraft.autoland(false);
    groundLanding=false;
    const auto=aircraft===drone&&$('flightMode').value==='auto';
    if(auto)aircraft.station(...aircraft.estimatedPosition);
    aircraft.manual=!auto;
  }
  function applyGroundWaypoint(){
    missionAircraft().station(...missionWaypoints[missionSequence]);
  }
  function groundCommand(data,reply){
    if(data?.type!=='command'||!Number.isSafeInteger(data.id))return;
    const answer=(ok,message)=>reply.postMessage({type:'commandResult',id:data.id,ok,message});
    const aircraft=missionAircraft();
    if(!stationAircraft&&(!drone?.active||!missionReady)){
      answer(false,'Mission control is unavailable for this runtime.');
      return;
    }
    if(data.command==='land-island'){
      if(!stationAircraft?.hasAutoland||aircraft.disarmed){answer(false,'An airborne NPC drone is required.');return;}
      if(groundLanding){answer(false,'The drone is already landing on the island.');return;}
      missionWaypoints=[[islandPad.x,islandPad.y,islandTop+2.5]];
      missionSequence=0;missionPhase='active';groundLanding=true;
      aircraft.manual=false;
      applyGroundWaypoint();
      answer(true,'Approaching the island helipad.');
    }else if(data.command==='upload'){
      const points=data.waypoints;
      if(!Array.isArray(points)||points.length<1||points.length>7||
        !points.every(point=>Array.isArray(point)&&point.length===3&&point.every(Number.isFinite)&&
          Math.abs(point[0])<=1000&&Math.abs(point[1])<=1000&&point[2]>=1&&point[2]<=120)){
        answer(false,'Enter 1–7 ENU waypoints within 1 km of the origin and 1–120 m up.');
        return;
      }
      holdGroundMission();
      missionWaypoints=points;missionSequence=0;missionPhase='loaded';
      answer(true,'Mission uploaded.');
    }else if(data.command==='start'){
      if(!missionWaypoints.length){answer(false,'Upload a mission first.');return;}
      if(aircraft.disarmed){answer(false,stationAircraft?'The NPC drone has landed.':'Arm the RDD2 in Rumoca Sim before starting.');return;}
      if(aircraft.landing||aircraft.takingOff){answer(false,'Wait for the current flight mode to finish.');return;}
      if(missionPhase==='complete')missionSequence=0;
      if(!stationAircraft&&flightControl.value!=='auto'){
        answer(false,'Select Auto in the RDD2 flight mode control before starting the mission.');
        return;
      }
      missionPhase='active';
      aircraft.manual=false;
      applyGroundWaypoint();
      answer(true,'Mission started.');
    }else if(data.command==='hold'){
      holdGroundMission();
      answer(true,'Holding position.');
    }
  }
  function stepGroundMission(aircraft){
    if(missionPhase!=='active')return;
    const {position,velocity}=aircraft.instruments();
    const [east,north,up]=missionWaypoints[missionSequence];
    if(groundLanding&&aircraft.landing){
      if(aircraft.landingState===4){
        aircraft.cut(true);aircraft.autoland(false);
        missionPhase='complete';groundLanding=false;
      }
    }else if(Math.hypot(position[0]-east,position[1]-north)<.60&&Math.abs(position[2]-up)<.28&&Math.hypot(...velocity)<.65){
      if(groundLanding){
        landingCueTime=-Infinity;aircraft.landingCue([0,0,0,0,0,0]);aircraft.autoland(true);
      }else if(missionSequence+1===missionWaypoints.length)missionPhase='complete';
      else{missionSequence++;applyGroundWaypoint();}
    }
  }
  function publishGroundTelemetry(time){
    const aircraft=missionAircraft();
    if(!aircraft||time<groundTime+.09||(!groundPort&&!groundTab))return;
    groundTime=time;
    const {position,velocity,roll,pitch,yaw}=aircraft.instruments();
    const snapshot={type:'telemetry',time,position:Array.from(position),velocity:Array.from(velocity),attitude:[roll,pitch,yaw],
      armed:!aircraft.disarmed,mission:{state:missionPhase,sequence:missionSequence,waypoints:missionWaypoints}};
    groundPort?.postMessage(snapshot);
    groundTab?.postMessage(snapshot);
  }
  const stationWind=new T.Vector2();
  function stepStationAircraft(time){
    if(!stationAircraft)return;
    stationTime??=time;
    if(time-stationTime>.25)stationTime=time-.25;
    if(time-stationTime<.005-1e-8)return;
    const [east,north]=stationAircraft.position;
    ocean.sampleWind(east,north,stationWind);
    stationAircraft.wind([stationWind.x,stationWind.y,0]);
    while(time-stationTime>=.005-1e-8){stationAircraft.step(.005);stationTime+=.005;}
  }
  function closeGroundLink(){
    groundPort?.close();groundPort=undefined;electrodeFrame.replaceChildren();
  }
  on(window,'message',event=>{
    const iframe=electrodeFrame.firstElementChild;
    if(!groundStation.open||!iframe||groundPort||event.origin!==location.origin||
      event.source!==iframe.contentWindow||event.data?.type!=='ocean-rdd2-ready')return;
    const channel=new MessageChannel();
    groundPort=channel.port1;groundTime=-Infinity;
    channel.port1.onmessage=event=>groundCommand(event.data,channel.port1);
    iframe.contentWindow.postMessage({type:'ocean-rdd2-connect'},location.origin,[channel.port2]);
  });
  const groundCameras=[['groundFlow','droneFlowRaw'],['groundLanding','dronePadRaw']].map(([dest,source])=>[$(dest).getContext('2d'),$(source)]);
  function electrodeAddress(){
    const deployed=document.querySelector('meta[name="ocean-electrode-url"]')?.content;
    const local=url.searchParams.get('electrode');
    const loopback=hostname=>['localhost','127.0.0.1','[::1]'].includes(hostname);
    if(local&&loopback(url.hostname)){
      const address=URL.parse(local,url);
      if(address&&/^https?:$/.test(address.protocol)&&loopback(address.hostname)&&!address.username&&!address.password)return address.href;
    }
    return deployed;
  }
  function stationAddress(){
    const address=new URL(electrodeAddress(),url);
    address.searchParams.set('airframe','drone');
    address.searchParams.set('connect','0');
    address.searchParams.set('harborChart','1');
    if(stationAircraft)address.searchParams.set('islandLanding','1');
    return address;
  }
  on($('groundStationTab'),'click',()=>{
    const address=stationAddress();
    const name='ocean-gcs-'+crypto.randomUUID().replaceAll('-','');
    address.searchParams.set('oceanChannel',name);
    groundTab?.close();
    const channel=new BroadcastChannel(name);
    groundTab=channel;
    groundTabSeenAt=performance.now();
    channel.onmessage=({data})=>{
      if(data?.type==='ocean-rdd2-ready')groundTabSeenAt=performance.now();
      else groundCommand(data,channel);
    };
    window.open(address.href,'_blank','noopener');
    groundStation.close();
  });
  on($('openGroundStation'),'click',async()=>{
    if(!electrodeAddress()||!groundControlAvailable()||groundStation.open)return;
    const button=$('openGroundStation');
    if(microduck&&!stationAircraft){
      button.disabled=true;
      try{
        loadingStationAircraft??=import('./drone.mjs').then(({surveyDrone})=>
          surveyDrone(T,scene,null,false,[islandPad.x-8,islandPad.y-6]));
        const aircraft=await loadingStationAircraft;
        if(signal.aborted){aircraft.remove();return;}
        stationAircraft=aircraft;
      }catch(error){
        loadingStationAircraft=undefined;
        button.textContent='Ground station unavailable';button.title=error.message;
        console.error(error);return;
      }finally{button.disabled=false;}
    }
    const iframe=document.createElement('iframe');
    iframe.title='CogniPilot Electrode Web';
    iframe.src=stationAddress().href;
    electrodeFrame.replaceChildren(iframe);
    $('groundStationTab').hidden=Boolean(stationAircraft);
    groundStation.classList.toggle('ground-station-side',Boolean(stationAircraft));
    if(stationAircraft)groundStation.show();
    else groundStation.showModal();
  });
  on(groundStation,'close',closeGroundLink);
  cleanup(closeGroundLink);
  cleanup(()=>groundTab?.close());
  cleanup(()=>stationAircraft?.remove());
  const downRangeRay=new T.Raycaster(),rangeProbe=new T.Vector3(),rangeNormal=new T.Vector3(),normalTransform=new T.Matrix3();
  function droneRangeAt(origin,direction,solidOnly=false){
    if(direction.z>=-.15)return;
    downRangeRay.set(origin,direction);downRangeRay.far=30;
    const hits=downRangeRay.intersectObjects([course.committee,shorePad],true);
    const hit=hits.find(hit=>!solidOnly||(hit.face&&
      rangeNormal.copy(hit.face.normal).applyNormalMatrix(normalTransform.getNormalMatrix(hit.object.matrixWorld)).z>.72));
    if(hit)return hit.point;
    let distance=0;
    for(let i=0;i<3;i++){
      rangeProbe.copy(origin).addScaledVector(direction,distance);
      const ground=wildlifeBed(rangeProbe.x,rangeProbe.y),water=ocean.sampleSurface(rangeProbe.x,rangeProbe.y,true);
      if(solidOnly&&ground<water+.025)return;
      const height=Math.max(ground,water);
      distance=(height-origin.z)/direction.z;
    }
    if(distance>=.015&&distance<=30)return rangeProbe.copy(origin).addScaledVector(direction,distance);
  }
  const groundCamerasOpen=()=>groundStation.open&&$('groundCameraFeeds').open;
  const droneSensorsOpen=()=>groundCamerasOpen()||hud.activePanel==='instruments'&&$('droneSensors').open;
  const clockedLanding=()=>world?.flight&&drone?.active&&drone.landing&&!stationAircraft;
  const landingSensorPose={position:new T.Vector3(),quaternion:new T.Quaternion()};
  const landingSensorTicks=10;
  function attachDownwardSensors(aircraft){
    if(downwardAircraft===aircraft)return downwardSensors;
    downwardSensors?.dispose();
    downwardAircraft=aircraft;
    return downwardSensors=droneSensors(T,renderer,{
      flowCanvas:$('droneFlowRaw'),padCanvas:$('dronePadRaw'),rangeAt:droneRangeAt,
      tags:stationAircraft?shorePad.userData.landingTags:course.landingTags,
      render(eye,target){
        const visible=aircraft.group.visible;
        aircraft.group.visible=false;
        try{
          renderer.setRenderTarget(target);
          drawWaterCamera(scene,eye,{airOnly:true,thumbnail:true});
        }finally{aircraft.group.visible=visible;}
      },
      reportFlow(sample,simulationTime){
        const {pixelFlow,quality,range}=sample;
        $('droneFlowReading').textContent=quality?pixelFlow.map(value=>value.toFixed(2)).join(' / ')+' px · '+quality+' quality':
          (Number.isFinite(range)?'No reliable image motion':'Surface outside range');
        $('droneFlowRaw').dispatchEvent(new CustomEvent('drone-optical-flow',{detail:{...sample,simulationTime}}));
      },
      reportRange(sample,simulationTime,landing){
        const display=$('droneLaserReading');
        display.textContent=sample?sample.range.toFixed(2)+' m slant range · '+sample.height.toFixed(2)+' m below':'No solid return';
        if(landing&&aircraft.landing)aircraft.landingRange(sample);
        display.dispatchEvent(new CustomEvent('drone-laser-range',{detail:{...sample,simulationTime}}));
      },
      reportPad(cue,stamp,confidence){
        $('dronePadReading').textContent=cue?'Helipad locked':confidence?'Confirming helipad':'Searching for helipad';
        landingCueTime=stamp;
        if(aircraft.landing)aircraft.landingCue(cue??[0,0,0,0,0,0]);
      }
    });
  }
  function flightInputAvailableTicks(){
    const mission=missionReady&&drone?.active&&!stationAircraft&&missionPhase==='active';
    if(!clockedLanding()&&!mission){
      nextLandingTick=undefined;
      return Infinity;
    }
    const committed=Math.round(world.time*100),scheduled=world.scheduledSteps;
    nextLandingTick??=Math.ceil((committed+scheduled)/landingSensorTicks)*landingSensorTicks;
    if(committed>=nextLandingTick&&!scheduled){
      if(clockedLanding()){
        const sensors=attachDownwardSensors(drone);
        if(!sensors.landingReady&&!sensors.landingFailed)return 0;
        if(sensors.landingFailed)drone.landingCue([0,0,0,0,0,0]);
        else{
          const [w,x,y,z]=world.flight.get('quaternion');
          landingSensorPose.position.fromArray(world.flight.get('position'));
          landingSensorPose.quaternion.set(x,y,z,w);
          course.setDeckPose();
          course.committee.updateMatrixWorld(true);
          shorePad.updateWorldMatrix(true,true);
          sensors.step(world.time*1000,world.time,landingSensorPose,$('flowSensor').value,
            false,droneSensorsOpen(),true,'simulation');
        }
      }
      if(mission)stepGroundMission(drone);
      nextLandingTick+=landingSensorTicks;
    }
    return Math.max(0,nextLandingTick-committed-scheduled);
  }
  function drawDroneSensors(now,time){
    const aircraft=stationAircraft??(drone?.active?drone:null);
    if(!aircraft)return;
    const open=droneSensorsOpen(),clocked=clockedLanding();
    if(!downwardSensors&&!open&&!aircraft.landing)return;
    if(!clocked&&aircraft.landing&&time-landingCueTime>.25)aircraft.landingCue([0,0,0,0,0,0]);
    attachDownwardSensors(aircraft).step(now,time,aircraft.group,$('flowSensor').value,open,open,
      aircraft.landing,clocked?'presentation':'visual');
    if(groundCamerasOpen())for(const [context,source] of groundCameras)context.drawImage(source,0,0);
  }
  cleanup(()=>downwardSensors?.dispose());
  function placeCruiserCamera(eye,id){
    const [position,look,up]=cruiserViews[id];
    eye.position.fromArray(position);motor.group.localToWorld(eye.position);
    if(up)eye.up.fromArray(up);else eye.up.set(0,0,1);
    eye.up.applyQuaternion(motor.group.quaternion);
    if(id==='motorCabin'){
      const yaw=0,pitch=-.078;
      fpvForward.set(position[0]+Math.cos(pitch)*Math.cos(yaw),position[1]+Math.cos(pitch)*Math.sin(yaw),position[2]+Math.sin(pitch));
    }else fpvForward.fromArray(look);
    eye.lookAt(motor.group.localToWorld(fpvForward));
  }
  // Render one active sensor per tick. The multiview display shares a GPU target
  // and independently retains the latest image from each camera.
  const feedWidth=256,feedHeight=144;
  const motorEye=motor&&new T.PerspectiveCamera(64,feedWidth/feedHeight,.045,objectDrawRange);
  const feedTarget=motor&&new T.WebGLRenderTarget(feedWidth,feedHeight);
  if(feedTarget){feedTarget.texture.colorSpace=T.SRGBColorSpace;motorEye.layers.enable(1);motorEye.layers.enable(3);}
  const feedPixels=motor&&new Uint8Array(feedWidth*feedHeight*4);
  const feeds=motor?[...$('cruiserCameras').querySelectorAll('canvas')].map(canvas=>{
    const ctx=canvas.getContext('2d');return {canvas,ctx,image:ctx.createImageData(feedWidth,feedHeight)};
  }):[];
  const coneToggle=$('cameraCones');
  let cones,coneEye;
  cleanup(()=>cones?.dispose());
  function drawCameraCones(view,diagnosticRenderer){
    if(animalId)return;
    cones??=cameraCones(T);
    coneEye??=new T.PerspectiveCamera(52,1);
    cones.clear();
    if(motor){
      const colors=[0x75eefa,0xffb568,0xff90ad,0xa4ed8d,0xbb9aff];
      feeds.forEach(({canvas},i)=>{
        const id=canvas.dataset.camera;
        if(id===view)return;
        placeCruiserCamera(motorEye,id);
        cones.perspective(id,motorEye,5,colors[i]);
      });
    }else if(sub?.active&&view!=='onboard'){
      placeSensor(sensorEye);cones.perspective('Piccard optical camera',sensorEye,7,0x75eefa);
    }else if(drone?.active&&view!=='fpv'){
      coneEye.aspect=camera.aspect;placeDroneCamera(coneEye);
      cones.perspective('RDD2 FPV camera',coneEye,6,0x75eefa);
    }else if(hasMastCameras&&!sub?.active&&!drone?.active){
      boat.cameraPorts.forEach((port,i)=>cones.mast('Mast lens '+(i+1),boat.group,port,i*Math.PI/2,3));
    }
    cones.draw(diagnosticRenderer,camera);
  }
  let feedIndex=0,lastFeed=-Infinity;
  function drawCruiserFeeds(now){
    if(!motor||animalId||!$('cruiserCameras').open||now-lastFeed<55)return;
    const view=$('echoCamera').value;
    const {canvas,ctx,image}=view==='all'?feeds[feedIndex++%feeds.length]:feeds.find(f=>f.canvas.dataset.camera===view);
    placeCruiserCamera(motorEye,canvas.dataset.camera);lastFeed=now;
    const destination=renderer.getRenderTarget();
    try{
      renderer.setRenderTarget(feedTarget);
      drawWaterCamera(scene,motorEye,{waterFog:underwaterFog,renderBelow,thumbnail:true});
      renderer.readRenderTargetPixels(feedTarget,0,0,feedWidth,feedHeight,feedPixels);
    }finally{
      renderer.setRenderTarget(destination);
    }
    const stride=4*feedWidth;
    for(let y=0;y<feedHeight;y++)image.data.set(feedPixels.subarray(y*stride,(y+1)*stride),(feedHeight-1-y)*stride);
    ctx.putImageData(image,0,0);
  }
  function publishOpticalFrame(time){
    const stride=320*4;
    for(let y=0;y<238;y++)sensorImage.data.set(sensorPixels.subarray(y*stride,(y+1)*stride),(237-y)*stride);
    sensorCanvas.putImageData(sensorImage,0,0);
    sensorCanvas.canvas.dispatchEvent(new CustomEvent('piccard-optical-frame',{detail:{simulationTime:time,image:sensorImage}}));
  }
  function drawOpticalCamera(now,time){
    if(sensorFence){
      const status=gl.clientWaitSync(sensorFence,0,0);
      if(status===gl.TIMEOUT_EXPIRED)return;
      discardOpticalRead();
      if(status!==gl.WAIT_FAILED){
        gl.bindBuffer(gl.PIXEL_PACK_BUFFER,sensorPack);
        try{gl.getBufferSubData(gl.PIXEL_PACK_BUFFER,0,sensorPixels);}
        finally{gl.bindBuffer(gl.PIXEL_PACK_BUFFER,null);}
        publishOpticalFrame(sensorStamp);
      }
    }
    if(now-lastPreview<200)return;
    lastPreview=now;
    if(!sensorTarget){
      sensorCanvas=$('sensorCam').getContext('2d');
      sensorTarget=new T.WebGLRenderTarget(320,238);
      sensorTarget.texture.colorSpace=T.SRGBColorSpace;
      sensorPixels=new Uint8Array(320*238*4);
      sensorImage=sensorCanvas.createImageData(320,238);
      if(renderer.capabilities.isWebGL2){
        sensorPack=gl.createBuffer();
        if(sensorPack){
          gl.bindBuffer(gl.PIXEL_PACK_BUFFER,sensorPack);
          gl.bufferData(gl.PIXEL_PACK_BUFFER,sensorPixels.byteLength,gl.STREAM_READ);
          gl.bindBuffer(gl.PIXEL_PACK_BUFFER,null);
        }
      }
    }
    // The sensor has fixed intrinsics in both FPV and external views.
    sensorEye.layers.enable(1);
    placeSensor(sensorEye);
    const map=sub.mapGroup.visible;
    sub.mapGroup.visible=false;
    const destination=renderer.getRenderTarget();
    try{
      renderer.setRenderTarget(sensorTarget);
      drawWaterCamera(scene,sensorEye,{waterFog:underwaterFog,renderBelow,thumbnail:true,band:.6,
        pictureSize:{width:320,height:238},physicalPort:opticalPort});
      if(sensorPack){
        // Queue the transfer while the sensor framebuffer is bound. The next
        // rendered frame polls the fence without waiting for the GPU.
        gl.bindBuffer(gl.PIXEL_PACK_BUFFER,sensorPack);
        try{
          gl.readPixels(0,0,320,238,gl.RGBA,gl.UNSIGNED_BYTE,0);
          sensorFence=gl.fenceSync(gl.SYNC_GPU_COMMANDS_COMPLETE,0);
          sensorStamp=time;
        }finally{gl.bindBuffer(gl.PIXEL_PACK_BUFFER,null);}
      }
      if(!sensorFence)renderer.readRenderTargetPixels(sensorTarget,0,0,320,238,sensorPixels);
    }finally{
      renderer.setRenderTarget(destination);
      sub.mapGroup.visible=map;
    }
    if(!sensorFence)publishOpticalFrame(time);
  }
  const analog=new Map(),keyboard=keyboardSticks(),stickIndicators=[],pressedMotion=new Map();
  const fastControl=()=>keys.has('ShiftLeft')||keys.has('ShiftRight');
  const fineControl=()=>keys.has('ControlLeft')||keys.has('ControlRight');
  const motionGain=()=>controlGain({fast:fastControl(),fine:fineControl()});
  const clampAxis=value=>Math.max(-1,Math.min(1,value));
  const shaftLever=$('shaftLever');
  let shaftCommand=0,heldLever;
  const speedLever=()=>fineControl()?.25:fastControl()?1:.72;
  const poweredBoatTask=motor?motorboatTask:tender?whalerTask:null;
  const poweredBoatPolicy=poweredBoatTask&&createPlayablePolicy(poweredBoatTask);
  function updateShaft(){
    if(!(motor||tender))return;
    const forward=(keys.has('KeyW')?keyboard.get('KeyW'):0)+(analog.get('KeyW')??0);
    const reverse=(keys.has('KeyS')?keyboard.get('KeyS'):0)+(analog.get('KeyS')??0);
    const command=animalId||microduck||document.hidden?0:clampAxis(heldLever??speedLever()*(forward-reverse));
    if(command!==shaftCommand){
      shaftCommand=command;
      shaftLever.value=String(Math.round(100*command));
      $('shaftPercent').value=shaftLever.value+'%';
    }
    world.set('throttleLever',command);
  }
  if(motor||tender){
    shaftLever.value='0';$('shaftPercent').value='0%';
    shaftLever.oninput=()=>{heldLever=shaftLever.valueAsNumber/100;helm();};
    function releaseLever(){
      if(heldLever===undefined)return;
      heldLever=undefined;helm();
    }
    for(const event of ['blur','keyup'])shaftLever.addEventListener(event,releaseLever);
    for(const event of ['pointerup','pointercancel'])on(window,event,releaseLever);
  }
  const subMode=$('subMode');
  // Older sessions saved layout-specific modes that now map to position hold.
  if(!subMode.value)subMode.value='0';
  subMode.onchange=event=>{
    releaseControls();touchControls();
    if(event)focusGame();
  };
  const subBallastLabel=$('subBallastLabel'),subBallastMode=$('subBallastMode'),
    subBallastSlider=$('subBallastSlider'),subBallastFill=$('subBallastFill'),
    subBallastTarget=$('subBallastTarget'),subBallastStatus=$('subBallastStatus');
  function updateSubBallast(){
    const available=!animalId&&sub?.active&&sub.hasBallastTrim;
    subBallastLabel.hidden=!available;
    subBallastSlider.hidden=!available||subBallastMode.value!=='manual';
    subBallastStatus.hidden=!available||!sub.frame?.tankLitres;
    if(!available)return;
    const disabled=!sub.manual||sub.seatedOnLift||sub.breached;
    subBallastMode.disabled=subBallastFill.disabled=disabled;
    const fill=subBallastFill.valueAsNumber;
    const target=fill+'%';
    if(subBallastTarget.value!==target)subBallastTarget.value=target;
    sub.ballastTrim=subBallastMode.value==='float'?0:subBallastMode.value==='manual'?fill/100:-1;
    if(!subBallastStatus.hidden){
      const [fore,aft]=sub.frame.tankLitres;
      const detail='Tank fill · Forward '+fore.toFixed(2)+' L · Aft '+aft.toFixed(2)+' L';
      if(subBallastStatus.value!==detail)subBallastStatus.value=detail;
    }
  }
  on(subBallastMode,'change',updateSubBallast);
  on(subBallastFill,'input',updateSubBallast);
  let startLearned=url.searchParams.get('control')==='diver'&&url.searchParams.get('diveMode')==='learned';
  let touchFastSwim=false;
  const torchDemand=new Map();
  const sharkPresetKey='ocean.shark.controller';
  let sharkPreset='pretrained';
  try{if(localStorage.getItem(sharkPresetKey)==='deterministic')sharkPreset='deterministic';}catch{}
  const sharkController=$('sharkController');
  let sharkChoices=[];
  function syncSharkController(){
    const visible=animalKind()==='shark'&&ownsAnimal();
    $('sharkControllerLabel').hidden=!visible;
    if(!visible)return;
    const checkpoint=getAppliedPolicy('shark'),weights=JSON.stringify(checkpoint?.weights);
    sharkChoices=savedTrainingPolicies('shark');
    let current=sharkChoices.find(choice=>JSON.stringify(choice.checkpoint.weights)===weights);
    if(checkpoint&&!current){
      current=rememberTrainingPolicy('shark',checkpoint,'Previously applied policy');
      sharkChoices.push(current);
    }
    sharkController.replaceChildren(new Option('Deterministic','deterministic'),new Option('Pre-trained RL','pretrained'),
      ...sharkChoices.map(choice=>new Option(choice.name+' · round '+choice.checkpoint.bestRound,choice.id)));
    sharkController.value=current?.id??sharkPreset;
  }
  on(sharkController,'change',()=>{
    const choice=sharkChoices.find(entry=>entry.id===sharkController.value);
    setAppliedPolicy('shark',choice?.checkpoint??null);
    if(!choice){
      sharkPreset=sharkController.value;
      try{localStorage.setItem(sharkPresetKey,sharkPreset);}catch{}
    }
    lastInput=-Infinity;$('view').focus();
  });
  on(trainer.dialog,'close',syncSharkController);
  $('diverTorch').onclick=()=>{
    if(animalKind()!=='diver'||!ownsAnimal())return;
    torchDemand.set(animalId,!torchDemand.get(animalId));lastInput=-Infinity;
    updateTorchButton();$('view').focus();
  };
  function updateTorchButton(){
    const on=!!torchDemand.get(animalId);
    $('diverTorch').textContent=on?'Stow flashlight':'Equip flashlight';
    $('diverTorch').setAttribute('aria-pressed',String(on));
  }
  let stickPreference=saved?.sticks,animalId,lastClaim=-Infinity,lastInput=-Infinity,rosterRevision=-1;
  const flyingGull=()=>gullIndex(animalId)>=0;
  const animalKind=()=>flyingGull()?'gull':remote.npc.animals.get(animalId)?.kind;
  const ownsAnimal=()=>Boolean(animalId&&remote.npc.seat(animalId)===remote.npc.self);
  const animalLabel=a=>fleetModels[a.kind]+(a.id===a.kind?'':' '+a.id.split('-')[1]);
  const fleetRoster=$('fleetRoster'),fleetEntries=$('fleetEntries'),fleetCount=$('fleetCount');
  const fleetPings=new Map();
  const nameplates=fleetNameplates(T,$('fleetNameplates'));
  let showNameplates=false,nameplateEntries=[];
  const fleetModels={...vesselNpcNames,whaler:'Boston Whaler 190',gull:'Herring gull',whale:'Humpback whale',shark:'Great white shark',manta:'Manta ray',diver:'Scuba diver',microduck:'MicroDuck'};
  function fleetModel(kind,id){
    const label=fleetModels[kind]??'—';
    const number=kind==='hobie'?remote.fleetNumber(id):undefined;
    return Number.isInteger(number)?label+' #'+number:label;
  }
  const racePanel=$('racePanel'),raceSidebar=$('raceSidebar');
  const npcStage=['Prestart','Crossing start','Mark 1','Mark 2','Heading to finish','Finished'];
  const hostControls=$('roomHostControls'),hostTarget=$('hostTarget'),transferHost=$('transferHost');
  let fleetSignature='',hostTargets='',lastFleetReport=-Infinity,poweredBoatUsesPolicy=false,npcRosterCount=0;
  const rosterTargets=new WeakMap();
  let nextRosterTarget=0;
  function rosterKey(target){
    if(!rosterTargets.has(target))rosterTargets.set(target,++nextRosterTarget);
    return rosterTargets.get(target);
  }
  hostTarget.onchange=()=>{transferHost.disabled=!hostTarget.value;};
  transferHost.onclick=()=>{
    if(remote.npc.transferHost(hostTarget.value))hostControls.hidden=true;
  };
  $('restartRace').onclick=()=>{
    if(chatScope)remote.npc.restartRace(Math.floor(Date.now()/1000)+300);
  };
  const roomAutoSails=$('roomAutoSails'),roomAutoHelm=$('roomAutoHelm'),roomAutoCrew=$('roomAutoCrew');
  roomAutoSails.onchange=roomAutoHelm.onchange=roomAutoCrew.onchange=()=>{
    remote.npc.setSailingRules(roomAutoSails.checked,roomAutoHelm.checked,roomAutoCrew.checked);
    syncSailingRules();
  };
  // What the race host allows, as every player sees it in the race panel.
  const assistsText=(sails,helms,crew)=>{
    const allowed=[sails&&'sail trim',helms&&'helm autopilot',crew&&'crew weight'].filter(Boolean);
    return allowed.length===3?'Assists: all allowed':allowed.length?'Assists allowed: '+allowed.join(', '):'Assists: none (full manual)';
  };
  function syncSailingRules(){
    const connected=remote.connected,rules=remote.npc.sailingRules;
    const sails=!connected||rules.autoSails,helms=!connected||rules.autoHelm,crew=!connected||rules.autoCrew;
    if(roomAutoSails.checked!==sails)roomAutoSails.checked=sails;
    if(roomAutoHelm.checked!==helms)roomAutoHelm.checked=helms;
    if(roomAutoCrew.checked!==crew)roomAutoCrew.checked=crew;
    const assists=connected?assistsText(sails,helms,crew):'';
    if($('raceAssists').textContent!==assists)$('raceAssists').textContent=assists;
    if(roomAllowsCrew!==crew){roomAllowsCrew=crew;applyCrewRule?.();}
    if(sailingRoom===connected&&roomAllowsSails===sails&&roomAllowsHelm===helms)return;
    if(!sails&&roomAllowsSails&&model){
      adoptManualSails?.();
      if(mainsheetTarget<0){roomMainsheetHold=true;commandMainsheet(mainsheetPosition());}
    }else if(sails&&!roomAllowsSails&&roomMainsheetHold){
      roomMainsheetHold=false;commandMainsheet(-1);
    }
    sailingRoom=connected;roomAllowsSails=sails;roomAllowsHelm=helms;
    sailAero.onchange();
    applyDeckRules?.();
    const controller=$('hobieController');
    controller.querySelector('[value="vmg"]').disabled=!helms;
    controller.querySelector('[value="rl"]').disabled=!helms||!sails;
    const useManual=!helms||(!sails&&controller.value==='rl');
    if(useManual&&model){
      manual=true;controller.value='manual';
      model.set('manualHelm',1);
    }
    touchControls();
  }
  function reportFleet(now,force=false){
    if(!force&&now-lastFleetReport<250)return;
    lastFleetReport=now;
    syncSailingRules();
    refreshCabinControls();
    const {animals,habitat,self,owner,host}=remote.npc,occupied=new Map(),npcs=[],health=new Map(),moderation=new Map();
    const entries=[];
    function addNameplate(id,kind,[name,model,,,controller,,,peerId],subject){
      const policy=peerId?controller+' · '+playerPing(peerId,now):controller;
      if(showNameplates)entries.push({id,kind,name,model,controller:policy,subject});
    }
    function addNpc(id,kind,row,subject){
      npcs.push(row);
      addNameplate('npc:'+id,kind,row,subject);
    }
    function moderate(label,key,apply){
      if(!host)return;
      moderation.set(key,{label,apply});
      return key;
    }
    for(let i=0;i<(encounterFrame?.[5].length??0);i+=2){
      const [id,hp]=encounterFrame[5].slice(i,i+2);
      if(id>0)health.set(id,hp);
    }
    const hullLost='Hull integrity 0%';
    const healthOf=id=>health.get(encounterId(id??'local'));
    const hpFor=id=>{
      const hp=healthOf(id);
      return hp===undefined?undefined:hp<=0?'Integrity 0%':Math.max(1,Math.round(hp))+' HP';
    };
    if(encounterFrame?.[0][0])addNpc('breakwater','shark',[remote.npcName('breakwater'),fleetModels.shark,undefined,false,'Autonomous patrol'],
      ()=>visitors.cameraSubject('breakwater'));
    function addAnimal(seat,kind,id,action){
      if(seat)occupied.set(seat,{kind,id});
      else addNpc(id,kind,[remote.npcName(id),fleetModels[kind],hpFor(id),false,'Autonomous patrol',id,action],
        ()=>visitors.cameraSubject(id));
    }
    for(const [id,animal] of animals){
      const action=!animal.seat&&host?moderate('Remove','animal-'+rosterKey(animal),()=>remote.npc.removeAnimal(animal)):undefined;
      addAnimal(animal.seat,animal.kind,id,action);
    }
    for(let i=0;i<habitat.gulls.length;i++){
      const id='gull-'+(i+1),seat=remote.npc.seat(id),key=remote.npc.gullKey(i);
      addAnimal(seat,'gull',id,!seat?moderate('Remove','gull-'+key,()=>removeGull(i,key)):undefined);
    }
    for(const [id,duck] of localDucks){
      const policy=duck===microduck?'Player':duck.choraleActivity??(duck.rollers?'Autonomous skating':'Autonomous patrol');
      duck.setProfileName(duckLabel(id)+' · '+policy);
      if(duck!==microduck){
        const action=host?moderate('Remove','duck-'+rosterKey(duck),()=>removeLocalDuck(id,duck)):undefined;
        addNpc(id,'microduck',[duckLabel(id),fleetModels.microduck,undefined,false,duck.choraleActivity??(duck.rollers?'Autonomous skating':'Autonomous patrol'),id,action],
          ()=>duck.subject);
      }
    }
    if(parkedLocalBoat)addNpc('local-boat',cat?'hobie':'sloop',
      [vehicleForRole('boat',cat).label,fleetModel(cat?'hobie':'sloop'),undefined,false,manual?'Manual controls held':'Autopilot','local-boat'],()=>boat?.group);
    if(parkedLocalDrone)addNpc('local-drone','drone',['RDD2 drone',fleetModel('drone'),undefined,false,'Position hold','local-drone'],()=>drone?.group);
    if(parkedLocalSub)addNpc('local-sub','sub',['Piccard Sub',fleetModel('sub'),undefined,false,'Autopilot','local-sub'],()=>sub?.mesh);
    const selected=targetSelect.value,localModel=occupied.get(self)?.kind??animalKind()??(selected==='boat'?(cat?'hobie':'sloop'):selected);
    const selectedLabel=id=>$(id).selectedOptions[0]?.text;
    const diver=animals.get(animalId);
    const policy=localModel==='hobie'?selectedLabel('hobieController'):
      localModel==='sloop'?(manual?'Manual':'Autopilot'):
      localModel==='shark'?selectedLabel('sharkController'):
      localModel==='diver'?(diver?.auto?'Auto patrol':diver?.learned?'Learned swim':'Manual'):
      localModel==='sub'?(sub?.manual?selectedLabel('subMode'):'Autopilot'):
      localModel==='drone'?(drone?.learned?'RL policy':selectedLabel('flightMode')):
      localModel===poweredBoatTask?.id&&poweredBoatUsesPolicy?'RL policy':'Manual';
    remote.setControlPolicy(localModel,policy);
    const cruiserDamage=localModel==='motorboat'&&world?.hasEncounter?world.get('boatDamage'):null;
    const vesselPlayer=['sub','motorboat','sloop','hobie','drone'].includes(localModel);
    const lost=vesselPlayer&&(localModel==='sub'&&sub?.breached||cruiserDamage?.[0]===0||healthOf(self)===0);
    const lossDisplay=$('vesselLoss');
    const notice=lost?hullLost+' · Vehicle lost · Respawn to recover':'';
    if(lossDisplay.value!==notice)lossDisplay.value=notice;
    lossDisplay.hidden=!lost;
    const name=remote.playerName(),peers=remote.players();
    hostControls.hidden=!chatScope||owner!==self;
    if(!hostControls.hidden){
      const options=peers.filter(peer=>remote.npc.canTransferTo(peer.id)).map(({id,name})=>[id,name]);
      const signature=JSON.stringify(options);
      if(signature!==hostTargets){
        hostTargets=signature;
        const selectedHost=hostTarget.value;
        hostTarget.replaceChildren(new Option('Select a player',''),...options.map(([id,name])=>new Option(name,id)));
        hostTarget.value=options.some(([id])=>id===selectedHost)?selectedHost:'';
        hostTarget.disabled=options.length===0;
        hostTarget.onchange();
      }
    }
    const players=[[name+' (you)',fleetModel(localModel,self),lost?hullLost:penaltyTurns?'Flag · '+turnCount(penaltyTurns):hpFor(self),remote.connected&&owner===self,policy]];
    for(const peer of peers){
      const hosted=occupied.get(peer.id);
      const kind=hosted?.kind??peer.controlPolicy?.[0]??peer.model;
      const peerPolicy=peer.controlPolicy?.[0]===kind?peer.controlPolicy?.[1]:undefined;
      const action=remote.npc.canKick(peer.id)?moderate('Kick','peer-'+peer.id,()=>remote.npc.kick(peer.id)):undefined;
      const row=[peer.name,fleetModel(kind,peer.id),peer.penalty?'Flag · '+turnCount(peer.penalty):hpFor(peer.id),owner===peer.id,peerPolicy??'Policy unavailable',undefined,action,peer.id];
      players.push(row);
      addNameplate('peer:'+peer.id,kind,row,at=>hosted?visitors.cameraSubject(hosted.id):remote.nameplateSubject(peer.id,kind,at));
    }
    for(const [i,row] of habitat.vessels.entries()){
      const id='npc-'+(i+1),status=npcTraffic?.raceStatus?.(id);
      const progress=status?.penalty?'Flag · '+turnCount(status.penalty)+(status.turnDegrees?' · '+Math.round(status.turnDegrees)+'°':''):status?.stage===5?`Finished ${lapClock(Math.round(status.lapTime*10))}`:npcStage[status?.stage];
      const policy=row.kind==='hobie'?(row.policyName??hobieControllers[row.controller??'vmg']):npcTraffic?.flightStatus(id)??'Autonomous patrol';
      const action=host?moderate('Remove','vessel-'+rosterKey(row),()=>removeNpcVessel(row)):undefined;
      addNpc(id,row.kind,[remote.npcName(id),fleetModel(row.kind,id),hpFor(id)??progress,false,policy,canTakeover(id)?id:undefined,action],
        ()=>npcTraffic?.subject(id));
    }
    npcRosterCount=npcs.length;
    nameplateEntries=entries;
    const rows=[...players,...npcs],signature=JSON.stringify(rows);
    if(signature===fleetSignature){updateFleetPings(now);return;}
    fleetSignature=signature;
    fleetCount.textContent=rows.length;
    fleetPings.clear();
    fleetEntries.replaceChildren(...rows.map(([name,model,progress,host,policy,id,action,peerId])=>{
      const row=document.createElement('tr'),participant=row.insertCell();
      participant.textContent=name;
      if(host){
        const label=document.createElement('small');
        label.textContent='Host';
        participant.append(label);
      }
      if(peerId){
        const label=document.createElement('small');
        label.title='Round-trip time from this browser';
        participant.append(label);
        fleetPings.set(peerId,label);
      }
      const cell=row.insertCell();
      cell.textContent=model;
      if(policy){
        const detail=document.createElement('small');
        detail.textContent=policy;
        cell.append(detail);
      }
      if(progress){
        const detail=document.createElement('small');
        detail.textContent=progress;
        cell.append(detail);
      }
      if(id&&canTakeover(id)){
        const take=document.createElement('button');
        take.type='button';take.textContent='Take control';
        take.setAttribute('aria-label','Take control of '+name);
        take.onclick=()=>{void takeControl(id);};
        cell.append(take);
      }
      if(action){
        const {label,apply}=moderation.get(action),button=document.createElement('button');
        button.type='button';button.textContent=label;
        button.setAttribute('aria-label',label+' '+name);
        button.onclick=async()=>{
          button.disabled=true;
          await apply();
          reportFleet(performance.now(),true);
          button.disabled=false;
        };
        cell.append(button);
      }
      return row;
    }));
    updateFleetPings(now);
  }
  function playerPing(id,now){
    const ping=remote.npc.peerPingMs(id,now);
    return ping===undefined?'Ping —':`Ping ${ping<1?'<1':Math.round(ping)} ms`;
  }
  function updateFleetPings(now){
    for(const [id,label] of fleetPings){
      const overdue=remote.overdueNearbyPoseSlots(id,now);
      const text=playerPing(id,now)+(overdue?` · Pose overdue (${overdue})`:'');
      if(label.textContent!==text)label.textContent=text;
    }
  }
  function removeLocalDuck(id,duck){
    if(!remote.npc.host||duck===microduck||localDucks.get(id)!==duck)return false;
    cameras.remove(id);
    localDuckLifetimes.get(id)?.abort();
    localDuckLifetimes.delete(id);localDucks.delete(id);
    offlineProgress.remove(duck);registeredDucks.delete(duck);
    if(microduckId===id)microduckId=undefined;
    if(cameraMenu.value===id)cameraMenu.value='deck';
    [...cameraMenu.options].find(option=>option.value===id)?.remove();
    return true;
  }
  function removeNpcVessel(vessel){
    const index=remote.npc.habitat.vessels.indexOf(vessel);
    if(!remote.npc.removeVessel(vessel))return false;
    for(let i=index;i<=remote.npc.habitat.vessels.length;i++)cameras.remove('npc-'+(i+1));
    const view=cameraMenu.value,viewIndex=view.startsWith('npc-')?Number(view.slice(4))-1:-1;
    if(viewIndex===index)cameraMenu.value='deck';
    else if(viewIndex>index)cameraMenu.value='npc-'+viewIndex;
    syncNpcVessels(remote.npc.habitat.vessels);
    return true;
  }
  function removeGull(index,key){
    if(!remote.npc.removeGull(index,key))return false;
    for(let i=index;i<=remote.npc.habitat.gulls.length;i++)cameras.remove(i?'gull-'+(i+1):'gull');
    const viewIndex=gullIndex(cameraMenu.value);
    if(viewIndex===index)cameraMenu.value='deck';
    else if(viewIndex>index)cameraMenu.value=viewIndex===1?'gull':'gull-'+viewIndex;
    syncGullViews();
    return true;
  }
  let gullViewCount=1;
  function syncGullViews(){
    const count=remote.npc.habitat.gulls.length,menu=$('cameraDepth');
    const first=menu.querySelector('[value="gull"]');
    if(first.hidden!==(count===0))first.hidden=count===0;
    if(first.disabled!==(count===0))first.disabled=count===0;
    if(first.selected&&count===0)menu.value='deck';
    while(gullViewCount<count){gullViewCount++;menu.add(new Option('Gull '+gullViewCount+' cam','gull-'+gullViewCount));}
    while(gullViewCount>Math.max(1,count)){
      const option=menu.querySelector('[value="gull-'+gullViewCount+'"]');
      if(option?.selected)menu.value=count?'gull':'deck';
      option?.remove();gullViewCount--;
    }
    const call=$('gullCall'),hideCall=!menu.value.startsWith('gull');
    if(call.hidden!==hideCall)call.hidden=hideCall;
  }
  let spawnFeedbackTimer;
  function showSpawnResult(state,message){
    const button=$('spawnAnimal');
    clearTimeout(spawnFeedbackTimer);
    button.dataset.state=state;
    $('spawnResult').textContent=message;
    spawnFeedbackTimer=setTimeout(()=>delete button.dataset.state,2000);
  }
  const taxiNormal=new T.Vector3(),taxiRotation=new T.Quaternion(),taxiDeckPoint=new T.Vector3();
  const taxiSight=new T.Raycaster(),taxiEye=new T.Vector3(),taxiDirection=new T.Vector3();
  function readTaxiDeck(){
    course.setDeckPose();
    const pad=course.committeeHelipad;
    pad.getWorldPosition(taxiDeckPoint);pad.getWorldQuaternion(taxiRotation);
    taxiNormal.set(0,0,1).applyQuaternion(taxiRotation);
    const yaw=new T.Euler().setFromQuaternion(taxiRotation,'ZYX').z;
    return [...taxiDeckPoint.toArray(),yaw,-taxiNormal.x/taxiNormal.z,-taxiNormal.y/taxiNormal.z];
  }
  function flightInputs(nearby,time){
    const local=[...localDucks].map(([id,d])=>({slot:duckSlots.indexOf(id),...d.riderReport()}));
    remote.npc.reportDucks(local);
    const owner=remote.npc.self,ducks=local.map(d=>({...d,id:owner+'/'+d.slot}));
    for(const [peer,report] of remote.npc.peerDucks){
      if(time-report.at>1500){remote.npc.peerDucks.delete(peer);continue;}
      for(const d of report.rows)ducks.push({...d,id:peer+'/'+d.slot});
    }
    const actors=ducks.map(d=>d.beak);
    for(const v of [...nearby,...npcTraffic.observations])if(v.kind!=='drone')actors.push([v.x,v.y,v.z]);
    for(const id of remote.npc.animals.keys()){
      const p=visitors.cameraSubject(id)?.position;
      if(p)actors.push([p.x,p.y,Math.max(0,p.z)]);
    }
    for(const peer of remote.players()){
      const actor=remote.nameplateSubject(peer.id,peer.controlPolicy?.[0]??peer.model,time);
      const p=actor?.position??actor;
      if(p&&[p.x,p.y,p.z].every(Number.isFinite))actors.push([p.x,p.y,p.z]);
    }
    if(drone?.active)actors.push(Array.from(drone.position));
    const deck=readTaxiDeck(),home=[islandPad.x,islandPad.y,islandTop];
    const states=npcTraffic.droneStates(),bids=dispatchTaxis(states,ducks),air=new T.Vector2();
    for(const [name,d] of localDucks){
      const passenger=owner+'/'+duckSlots.indexOf(name);
      const flight=states.find(f=>f.passenger===passenger);
      d.taxi(flight,deck,flight&&npcTraffic.aircraftGroup(flight.id),()=>npcTraffic.passengerPort(flight.id));
    }
    grabRope.hidden=!(microduck?.ropeOffered||microduck?.aboard);
    grabRope.textContent=microduck?.aboard?'Open beak · release rope':'Grab rope';
    return id=>{
      const aircraft=states.find(f=>f.id===id);
      const obstacles=[shorePad,course.committee,boardwalkMesh].filter(Boolean);
      function occluded(d){
        if(aircraft?.phase!==2)return false;
        taxiEye.set(aircraft.east,aircraft.north,aircraft.height);
        taxiDirection.fromArray(d.beak).sub(taxiEye);
        const distance=taxiDirection.length();
        if(distance>17||taxiDirection.z>=0)return true;
        taxiSight.set(taxiEye,taxiDirection.normalize());taxiSight.far=distance-.04;
        return taxiSight.intersectObjects(obstacles,true).length>0;
      }
      ocean.sampleWind(aircraft?.east??home[0],aircraft?.north??home[1],air);
      return {deck:deck.slice(0,3),home,actors,dispatch:bids.get(id),wind:[air.x,air.y,0],ducks:ducks.map(d=>({...d,
        unavailable:states.some(f=>f.id!==id&&f.passenger===d.id&&
          (f.phase>=4||aircraft?.passenger!==d.id||f.id<id))||occluded(d)}))};
    };
  }
  const npcSurface=(x,y)=>ocean.sampleSurface(x,y);
  function npcIncidentSea(){
    const tile=world?.get('boatWater.tile'),omega=world?.get('swellOmega');
    if(!tile||!Number.isFinite(omega))return undefined;
    let swell=world.get('swell');
    if(model){
      const [amplitude,phase,k,bearing,east,north]=model.getMany(['swellAmplitude','swellPhase','swellK','swellBearing','east','north']);
      const x=k*Math.cos(bearing),y=k*Math.sin(bearing);
      swell=[amplitude,phase-east*x-north*y,x,y];
    }
    return {tile,tide:world.get('boatWater.tide'),swell:[...swell,omega]};
  }
  const npcError=reason=>{if(!signal.aborted)showSpawnResult('error',reason.message);};
  function duckLabel(id){const slot=duckSlots.indexOf(id);return slot>0?'MicroDuck '+(slot+1):'MicroDuck';}
  const nextPatrol=()=>duckSlots.slice(1).find(id=>!localDucks.has(id));
  function spawnRestriction(kind,count=1){
    if(kind!=='microduck')return remote.npc.spawnRestriction(kind,count);
    if(!remote.npc.host)return 'Only the host can spawn NPCs in this room.';
    if(loadingNpcMicroduck)return 'A MicroDuck is loading. Wait for it to appear before adding another.';
    return nextPatrol()?'':'All '+(duckSlots.length-1)+' MicroDuck patrol slots are occupied. Remove a patrol in the fleet roster to spawn another.';
  }
  function updateSpawnAvailability(){
    const kind=$('spawnKind').value,reason=spawnRestriction(kind);
    const raceReason=kind==='hobie'?spawnRestriction(kind,4):'';
    const notice=$('spawnWarning'),message=reason||raceReason;
    $('spawnAnimal').disabled=Boolean(reason);
    $('spawnHobieRace').disabled=Boolean(raceReason);
    if(notice.textContent!==message)notice.textContent=message;
    notice.hidden=!message;
  }
  async function addMicroduckPatrol(rollers){
    if(spawnRestriction('microduck')){updateSpawnAvailability();return;}
    const id=nextPatrol();
    loadingNpcMicroduck=true;updateSpawnAvailability();
    const patrolLifetime=new AbortController();
    try{
      const [{spawnBoardwalkPatrol},walk]=await Promise.all([import('./microduck-patrol.mjs'),openMicroduckWalk()]);
      const patrol=await spawnBoardwalkPatrol(T,scene,walk,microduckGround,microduckFootstep,canStepMicroduck,
        AbortSignal.any([duckLifetime.signal,patrolLifetime.signal]),rollers,duckSlots.indexOf(id));
      if(signal.aborted){patrolLifetime.abort();return;}
      attachLocalDuck(patrol);
      localDucks.set(id,patrol);
      localDuckLifetimes.set(id,patrolLifetime);
      patrol.startClock();
      cameraMenu.add(new Option(duckLabel(id),id));
      showSpawnResult('added',rollers?'MicroDuck is skating on the island boardwalk':'MicroDuck is patrolling the island boardwalk');
    }catch(reason){patrolLifetime.abort();npcError(reason);}
    finally{loadingNpcMicroduck=false;updateSpawnAvailability();}
  }
  function syncNpcVessels(rows){
    const menu=$('cameraDepth');
    if(rows.length&&!npcTraffic&&!npcTrafficLoad){
      npcTrafficLoad=import('./npc-vessels.mjs').then(({vesselTraffic})=>{
        if(signal.aborted)return;
        npcTraffic=vesselTraffic(T,scene,npcSurface,ocean.sampleWind,race,remote.npc,npcError,observeNpcFinish,npcIncidentSea,remote.fleetNumber,npcDiagnostics);
      }).catch(reason=>{npcError(reason);npcTrafficLoad=undefined;});
    }
    while(npcCamCount>rows.length){
      const option=menu.querySelector('[value="npc-'+npcCamCount--+'"]');
      if(option?.selected)menu.value='deck';
      option?.remove();
    }
    for(let i=0;i<rows.length;i++){
      const id='npc-'+(i+1),name=vesselNpcNames[rows[i].kind]+' · '+remote.npcName(id)+(rows[i].kind==='hobie'?
        ' · '+(rows[i].policyName??hobieControllers[rows[i].controller??'vmg']):'');
      let option=menu.querySelector('[value="'+id+'"]');
      if(!option){option=new Option(name,id);menu.add(option);}
      else if(option.text!==name)option.text=name;
    }
    npcCamCount=rows.length;
    npcRows=rows.slice();
  }
  const npcDiveSites=fixedSpawnPoints('diver');
  for(const site of npcDiveSites)$('npcDiveSite').add(new Option(site.label,site.id));
  const npcController=$('npcController');
  let hobieChoices=[];
  function syncHobieChoices(){
    const previous=npcController.value;
    hobieChoices=savedTrainingPolicies('hobie16');
    npcController.replaceChildren(...Object.entries(hobieControllers).map(([id,label])=>new Option(label,id)),
      ...hobieChoices.map(choice=>new Option(choice.name+' · round '+choice.checkpoint.bestRound,choice.id)));
    if(Array.from(npcController.options).some(choice=>choice.value===previous))npcController.value=previous;
  }
  const showNpcDiveSite=()=>{
    const hobie=$('spawnKind').value==='hobie';
    $('spawnHobieRace').hidden=$('npcControllerLabel').hidden=!hobie;
    $('npcDiveSiteLabel').hidden=$('spawnKind').value!=='diver';
    $('npcMicroduckModeLabel').hidden=$('spawnKind').value!=='microduck';
    if(hobie)syncHobieChoices();
    $('spawnResult').textContent='';
    updateSpawnAvailability();
  };
  on(trainer.dialog,'close',showNpcDiveSite);
  $('spawnKind').onchange=showNpcDiveSite;showNpcDiveSite();
  $('diverMode').onchange=()=>{
    if(animalKind()==='diver'&&ownsAnimal()){
      const mode=$('diverMode').value;
      const checkpoint=getAppliedPolicy('diver');
      remote.npc.diverMode(animalId,mode==='auto',mode==='learned',mode==='learned'?checkpoint?.weights:undefined);
      keys.clear();keyboard.clear();analog.clear();lastInput=-Infinity;
      touchControls();$('view').focus();
    }
  };
  $('spawnAnimal').onclick=()=>{
    const kind=$('spawnKind').value;
    if(kind==='microduck'){void addMicroduckPatrol($('npcMicroduckMode').value==='rollers');return;}
    const pendingStart=remote.npc.habitat.raceStart??0;
    const boundary=kind==='hobie'?(pendingStart>race.get('utc')?pendingStart:race.get('nextStart')):undefined;
    const site=kind==='diver'?npcDiveSites.find(p=>p.id===$('npcDiveSite').value):null;
    const choice=kind==='hobie'?hobieChoices.find(entry=>entry.id===npcController.value):null;
    const controller=choice?'rl':npcController.value;
    const weights=kind==='hobie'&&controller==='rl'?(choice?.checkpoint??getAppliedPolicy('hobie16'))?.weights:undefined;
    const id=remote.npc.spawn(kind,remote.seaTime(world?.time??model.time,performance.now()),boundary,$('wind').valueAsNumber,
      site?entryPose(site).diverSpawn:undefined,controller,weights,choice?.name);
    if(!id){showSpawnResult('error',spawnRestriction(kind)||'Spawn failed. Check the selected controller and wait for the simulation clock to start.');return;}
    updateSpawnAvailability();
    if(id.startsWith('gull-'))syncGullViews();
    if(id.startsWith('npc-'))syncNpcVessels(remote.npc.habitat.vessels);
    showSpawnResult('added',$('spawnKind').selectedOptions[0].text+(site?' patrolling at '+site.label:' added'));
  };
  $('spawnHobieRace').onclick=()=>{
    if(!remote.npc.canSpawn('hobie')||remote.npc.habitat.vessels.length+4>npcVesselLimit)return;
    const pending=remote.npc.habitat.raceStart??0;
    const start=pending>race.get('utc')?pending:race.get('nextStart');
    const now=remote.seaTime(world?.time??model.time,performance.now());
    for(const controller of Object.keys(hobieControllers)){
      remote.npc.spawn('hobie',now,start,$('wind').valueAsNumber,undefined,controller,
        controller==='rl'?getAppliedPolicy('hobie16')?.weights:undefined);
    }
    syncNpcVessels(remote.npc.habitat.vessels);
    showSpawnResult('added','Four Hobie controllers entered the regatta');
  };
  $('animalFeed').onclick=()=>{if(ownsAnimal())remote.npc.feed(animalId);$('view').focus();};
  $('gullCall').onclick=()=>{
    const view=$('cameraDepth').value;
    if(flyingGull()&&ownsAnimal())remote.npc.gullCall(gullIndex(animalId));
    else if(view.startsWith('gull'))remote.npc.gullCall(view==='gull'?0:Number(view.slice(5))-1);
    $('view').focus();
  };
  let lastFishPing=-Infinity;
  const fishDisplay=fishFinder($('animalSonar'));
  $('animalBreach').onclick=()=>{if(ownsAnimal())remote.npc.breach(animalId);$('view').focus();};
  const axis=(a,b,gain=motionGain())=>clampAxis(gain*(keyboard.get(a)-keyboard.get(b)+(analog.get(a)||0)-(analog.get(b)||0)));
  const controlKind=()=>animalId?animalKind():sub?.active?'sub':drone?.active?'drone':motor||tender?'motorboat':'boat';
  const panelSize=new ResizeObserver(([entry])=>document.body.style.setProperty('--panel-height',entry.target.offsetHeight+'px'));
  panelSize.observe($('vehiclePanel').parentElement);
  cleanup(()=>panelSize.disconnect());
  const manualSelected=()=>microduck?true:animalId?ownsAnimal()&&!remote.npc.animals.get(animalId)?.auto:sub?.active?sub.manual&&!sub.seatedOnLift:drone?.active?drone.manual:manual;
  const cockpit=$('hobieCockpit'),rudderSlider=$('hobieRudder'),mainsheetSlider=$('mainsheetSlider');
  let heldRudder=0,lastHelmLoad;
  const trimSync=[],trimStepSync=[];
  if(cat){
    rudderSlider.oninput=()=>{
      const value=rudderSlider.valueAsNumber;
      if(Math.abs(value)<=4)rudderSlider.value=0;
      const scaled=clamp01((Math.abs(value)-4)/96);
      heldRudder=scaled===0?0:-Math.sign(value)*Math.expm1(2.4*scaled)/Math.expm1(2.4);
      rudderSlider.setAttribute('aria-valuetext',heldRudder===0?'Centered':Math.round(100*Math.abs(heldRudder))+'% '+(heldRudder>0?'port':'starboard'));
      helm();
    };
    rudderSlider.onkeydown=event=>{
      const direction={ArrowLeft:-1,ArrowDown:-1,ArrowRight:1,ArrowUp:1}[event.key];
      if(!direction)return;
      event.preventDefault();
      rudderSlider.value=rudderSlider.valueAsNumber+5*direction;
      rudderSlider.oninput();
    };
    mainsheetSlider.disabled=!hasMainSheetCommand;
    mainsheetSlider.oninput=()=>{
      roomMainsheetHold=false;commandMainsheet(mainsheetSlider.valueAsNumber/100);
      drawCockpit();
    };
    for(const slider of cockpit.querySelectorAll('[data-trim]')){
      const id=slider.dataset.trim,control=$(id),readout=slider.closest('.trim-control').querySelector('output');
      slider.min=control.min;slider.max=control.max;slider.step=control.step||1;
      const sync=()=>{
        slider.value=control.value;slider.disabled=control.disabled;
        const value=$(id+'Value').value;
        if(readout.value!==value){readout.value=value;slider.setAttribute('aria-valuetext',value);}
      };
      trimSync.push(sync);
      // The cockpit follows a change in the controls at once, not on the next drawn frame. The
      // microtask runs after the control's own handler has written its readout.
      control.addEventListener('input',()=>queueMicrotask(()=>{sync();for(const step of trimStepSync)step();}));
      slider.oninput=()=>{
        control.value=slider.value;control.dispatchEvent(new Event('input'));drawCockpit();
      };
    }
    for(const toggle of cockpit.querySelectorAll('[data-trim-toggle]')){
      const control=$(toggle.dataset.trimToggle);
      trimSync.push(()=>{toggle.checked=control.checked&&!control.disabled;toggle.disabled=control.disabled;});
      toggle.oninput=()=>{
        control.checked=toggle.checked;control.dispatchEvent(new Event('input'));drawCockpit();
      };
    }
    for(const slider of cockpit.querySelectorAll('.trim-stepper input')){
      const label=slider.labels[0].textContent;
      for(const [direction,caption,place] of [[-1,'Decrease','before'],[1,'Increase','after']]){
        const button=document.createElement('button');
        button.type='button';button.textContent=direction<0?'−':'+';
        button.setAttribute('aria-label',caption+' '+label);
        slider[place](button);
        button.onclick=()=>{
          if(slider===rudderSlider)slider.value=slider.valueAsNumber+5*direction;
          else if(direction<0)slider.stepDown();else slider.stepUp();
          slider.dispatchEvent(new Event('input'));
        };
        trimStepSync.push(()=>{
          const limit=Number(direction<0?slider.min:slider.max);
          const disabled=slider.disabled||slider.valueAsNumber===limit;
          if(button.disabled!==disabled)button.disabled=disabled;
        });
      }
    }
  }
  function drawCockpit(){
    if(cockpit.hidden)return;
    const lift=model.has('foilLift')?model.get('foilLift'):null;
    const load=Number.isFinite(lift?.[1]+lift?.[3])?Math.round(Math.abs(lift[1]+lift[3])):0;
    const angle=model.has('rudder')?model.get('rudder'):heldRudder;
    // The tiller swings opposite the signed turn command.
    const pressure=Math.abs(angle)<.005?0:-Math.sign(angle)*clamp01(load/300);
    if(lastHelmLoad!==pressure){
      lastHelmLoad=pressure;
      const blue=[36,92,122],target=pressure<0?[48,173,105]:[227,61,69];
      const rgb=blue.map((value,index)=>Math.round(value+(target[index]-value)*Math.abs(pressure)));
      rudderSlider.style.setProperty('--helm-pressure','rgb('+rgb.join(' ')+')');
    }
    const trimOpen=$('crewTrim').open;
    if(!trimOpen&&!hud.compact)return;
    if(trimOpen)for(const sync of trimSync)sync();
    mainsheetSlider.value=Math.round(100*(mainsheetTarget<0?mainsheetPosition():mainsheetTarget));
    const payout=mainsheetSlider.value+'%',payoutLabel=hud.compact?payout:payout+' eased';
    if($('mainsheetValue').value!==payoutLabel){
      $('mainsheetValue').value=payoutLabel;mainsheetSlider.setAttribute('aria-valuetext',payout+' eased');
    }
    for(const sync of trimStepSync)sync();
  }
  function touchControls(){
    syncSharkController();

    analog.clear();
    const pad=$('sticks'),gull=flyingGull(),swimming=!!animalId&&!gull,boatActive=hasBoat&&!animalId&&!microduck&&!sub?.active&&!drone?.active;
    const animalSensors=$('animalSensors'),motorSensors=$('motorSensors'),subSensors=$('subPanel');
    const diver=animalKind()==='diver',canFeed=swimming&&!diver&&animalKind()!=='manta';
    $('diverModeLabel').hidden=!diver;
    $('diverTorch').hidden=!diver||!ownsAnimal();updateTorchButton();
    $('diverMode').disabled=!ownsAnimal();
    const learned=diver&&remote.npc.animals.get(animalId)?.learned;
    $('diverMode').value=learned?'learned':remote.npc.animals.get(animalId)?.auto?'auto':'manual';
    animalSensors.hidden=!canFeed;$('animalFeed').hidden=!canFeed;$('animalBreach').hidden=diver;motorSensors.hidden=!motor||!!animalId;
    subSensors.hidden=!!animalId||!!microduck||!sub?.active;
    $('subBattery').hidden=true;
    $('subAccessories').hidden=$('subDvlLabel').hidden=subSensors.hidden;
    if(sub)sub.mode=Number(subMode.value);
    $('subModeLabel').hidden=$('subPanel').hidden||Boolean(world&&!world.hasSubMode);
    subMode.disabled=!sub?.manual||sub.seatedOnLift||sub.breached;
    const verticalKeys=wasd()?'R/F':'W/S';
    const foreAftKeys=wasd()?'W/S':'↑/↓',sideKeys=wasd()?'Q/E':'←/→';
    $('sailKeys').textContent='A/D steer · W eases the sheets · S hauls them in'+(cat?' · ↑/↓ ballast forward/aft · ←/→ ballast port/starboard · R/F jib sheet · T/G main traveler · Q/E jib travelers · C releases the main traveler.':'.');
    $('motorKeys').textContent='W/S throttle · A/D helm · Arrows aim searchlight · Z/X lights · Space hoist · C anchor';
    $('subKeys').hidden=!sub?.active||sub.seatedOnLift;
    if(sub?.active)$('subKeys').textContent='↑/↓ pitch the bow · ←/→ or A/D yaw · W/S forward/back · Q/E '+
      (sub.mode===0?'strafe':'bank')+' · R/F rise/dive · '+
      (sub.mode===2?'Release pitch to stop rotating':'Release pitch to hold the angle')+(sub.mode===0?' · Release travel to hold station':'')+
      ' · Shift for faster travel · V view · Z lamp · X sonar map · C DVL rays';
    $('animalPilot').hidden=!swimming||diver&&remote.npc.animals.get(animalId)?.auto;$('gullKeys').hidden=!gull;
    if(swimming)$('swimKeys').textContent=(diver?(mobile?'Left stick forward to swim or walk':'W swim or walk · Release to coast'):'W/S swim effort')+(diver?(mobile?' · Left stick sideways to helicopter turn · ':' · A/D helicopter turn underwater · '):' · A/D turn · ')+
      (diver?(mobile?'Right stick pitches with fins · Center slider inflates / vents BCD':'R/F pitch with fins · ↑ inflate BCD / ↓ vent')+' · Combine with swim, turn or roll':
        wasd()?'R rise · F dive':animalKind()==='shark'?'↓ rise · ↑ dive':'↑ rise · ↓ dive')+
      ' · '+sideKeys+' roll'+(diver?' · Shift + W faster · V switch view':(animalKind()==='manta'?' · W cruise 3.5 m/s · Shift + W sprint 7 m/s':' · '+(wasd()?'X':'F or X')+' feed')+' · C breach');
    if(swimming&&animalKind()==='shark')$('swimKeys').textContent+=mobile?' · Sprint for burst effort':' · Shift + W sprint · Space mouth';
    if(learned)$('swimKeys').textContent=mobile?'Left stick forward/back and yaw · Center stick strafe and BCD · Right stick pitch and roll · 2× doubles rates':
      'W / S forward / back · A / D yaw · Q / E roll · R / F pitch · Z / C strafe · X flashlight · Shift doubles rates · = / − adjust BCD';
    $('hobieControllerLabel').hidden=!(cat&&boatActive);
    taxiCall.hidden=$('duckSongLabel').hidden=$('duckActuatorLabel').hidden=!microduck;
    $('sailAeroLabel').hidden=sailingRoom||!(hasSailAero&&boatActive);
    $('helm').hidden=Boolean(cat&&boatActive||animalId||motor||tender||microduck||sub?.seatedOnLift||drone?.active);$('motorPanel').hidden=!(motor||tender)||!!animalId||!!microduck;
    $('helm').disabled=boatActive&&!roomAllowsHelm;
    $('whalerKeys').hidden=!tender||!!animalId||!!microduck;
    document.querySelectorAll('[data-boat]').forEach(el=>el.hidden=!boatActive);
    physicsVisibility();
    mastButton.hidden=!boatActive||!hasMastCameras;
    if(mastButton.hidden){mastPanel.hidden=true;mastButton.setAttribute('aria-expanded','false');}
    $('trampoline').hidden=$('hobieTrim').hidden=$('outhaulControl').hidden=!cat||!boatActive;
    $('easeTraveler').hidden=!cat||!boatActive||!manual;
    hud.setSailing(boatActive);
    // The regatta (its countdown, course and lap boards) is for boats and drones; a MicroDuck visitor has no part in it.
    racePanel.hidden=selectedRole==='microduck'||agibotWalking;
    const sensorPanel=[animalSensors,motorSensors,subSensors].find(panel=>!panel.hidden);
    const rosterPanel=sensorPanel??raceSidebar;
    if(racePanel.parentElement!==rosterPanel)rosterPanel.prepend(racePanel);
    if(fleetRoster.parentElement!==rosterPanel){
      if(sensorPanel)sensorPanel.prepend(fleetRoster);
      else racePanel.after(fleetRoster);
    }
    raceSidebar.hidden=Boolean(sensorPanel);
    $('flightModeLabel').hidden=!drone?.active;
    $('duckSensors').hidden=!microduck;
    $('droneSensors').hidden=!drone?.active;
    $('openGroundStation').hidden=!(electrodeAddress()&&groundControlAvailable()&&vehicleCatalog.drone.capabilities.groundStation);
    if(!groundControlAvailable()&&groundStation.open)groundStation.close();
    $('autoLandMode').hidden=$('autoLandMode').disabled=!drone?.hasAutoland;
    $('missionFlightMode').hidden=$('missionFlightMode').disabled=!missionReady;
    if(drone?.active){
      const position=flightControl.value==='0'||flightControl.value==='acro-policy';
      $('flightKeys').textContent=foreAftKeys+(position?' forward/back · '+sideKeys+' strafe':' pitch · '+sideKeys+' roll')+
        ' · A/D yaw · '+verticalKeys+(position?' climb/descend':' throttle')+
        ' · Z flight mode · X lights · Shift+C arm/disarm'+(flightControl.value==='2'?' · Release roll/pitch to stop rotating':'');
    }


    $('dial').hidden=$('showCompass').getAttribute('aria-pressed')!=='true';
    covarianceVisibility();
    if(sub?.active)updateSurveyButton();
    else $('helm').textContent=manualSelected()?'Engage race autopilot':'Take the helm';
    $('helm').setAttribute('aria-pressed',String(!manualSelected()));
    stickIndicators.length=0;
    const hobie=cat&&boatActive;
    const show=stickPreference??(hobie||mobile||Boolean(drone?.active));
    $('showSticks').setAttribute('aria-pressed',String(show));
    cockpit.hidden=!show||!hobie;
    rudderSlider.disabled=!manualSelected();
    pad.replaceChildren();pad.hidden=hobie||!show||!manualSelected()||Boolean(drone?.active&&(drone.landing||drone.takingOff));
    helm();
    const sharkSprint=swimming&&animalKind()==='shark';
    if(!learned&&!sharkSprint)touchFastSwim=false;
    if(pad.hidden)return;
    if(learned||sharkSprint){
      const fast=document.createElement('button');fast.type='button';fast.className='swim-fast';
      fast.textContent=sharkSprint?'Sprint':'2×';fast.setAttribute('aria-label',sharkSprint?'Sprint swim':'Double swim and turn rates');fast.setAttribute('aria-pressed',String(touchFastSwim));
      fast.onclick=()=>{touchFastSwim=!touchFastSwim;fast.setAttribute('aria-pressed',String(touchFastSwim));};
      pad.append(fast);
    }
    const attitudeControl=drone?.active && !['0','acro-policy'].includes(flightControl.value);
    let leftLabel,rightLabel;
    if(animalId){
      leftLabel=gull?'Turn / flap or glide':diver?'Turn / move':'Turn / swim';
      rightLabel='Roll / pitch';
    }else if(microduck){
      leftLabel='Turn / walk';
    }else if(drone?.active){
      leftLabel=attitudeControl?'Yaw / throttle':'Yaw / climb';rightLabel=attitudeControl?'Roll / pitch':'Strafe / forward';
    }else if(sub?.active){
      leftLabel=sub.mode===0?'Strafe / travel':'Bank / travel';rightLabel='Aim yaw / pitch';
    }else{
      leftLabel=motor||tender?'Helm / throttle':'Rudder / sheet';
    }
    const layout=[[leftLabel,'KeyD','KeyW']];
    if(sub?.active&&!animalId&&!drone?.active){
      layout.splice(0,1,[leftLabel,'ArrowRight','ArrowUp'],['Rise / dive',null,'KeyW'],[rightLabel,'KeyD','AimUp']);
    }else if(rightLabel){
      if(diver)layout.push(learned?['Strafe / BCD','StrafeRight','VestInflate']:['BCD + / −',null,'VestInflate']);
      layout.push([rightLabel,'ArrowRight','ArrowUp']);
    }
    for(const [label,horizontal,vertical] of layout){
      const stick=document.createElement('div'),knob=document.createElement('span'),caption=document.createElement('small');
      stick.className='stick';if((sub?.active||diver)&&!horizontal)stick.classList.add('sub-heave');knob.className='knob';caption.textContent=label;stick.setAttribute('aria-label',label);
      stick.append(knob,caption);pad.append(stick);
      const opposite={KeyD:'KeyA',KeyW:'KeyS',ArrowUp:'ArrowDown',ArrowRight:'ArrowLeft',AimUp:'AimDown',VestInflate:'VestVent',
        StrafeRight:'StrafeLeft'};
      stickIndicators.push(()=>{
        const x=horizontal?axis(horizontal,opposite[horizontal]):0,y=motor&&!animalId?shaftCommand:vertical?axis(vertical,opposite[vertical]):0;
        knob.style.transform='translate('+x*25+'px,'+(-y*25)+'px)';
      });
      let finger=null;
      function move(e){
        const rect=stick.getBoundingClientRect(),half=rect.width/2,halfHeight=rect.height/2;
        let x=horizontal?(e.clientX-rect.left-half)/(half*.73):0,y=vertical?(rect.top+halfHeight-e.clientY)/(halfHeight*.73):0;
        const scale=Math.max(1,Math.hypot(x,y));x/=scale;y/=scale;
        if(horizontal)analog.set(horizontal,x);
        if(vertical)analog.set(vertical,y);
        helm();
      }
      stick.onpointerdown=e=>{if(finger!==null)return;e.preventDefault();finger=e.pointerId;stick.setPointerCapture(finger);move(e);};
      stick.onpointermove=e=>{if(e.pointerId===finger)move(e);};
      stick.onlostpointercapture=e=>{if(e.pointerId!==finger)return;finger=null;analog.delete(horizontal);analog.delete(vertical);knob.style.transform='';helm();};
    }
  }
  $('showSticks').onclick=()=>{stickPreference=$('showSticks').getAttribute('aria-pressed')!=='true';touchControls();};
  const targetSelect=$('controlTarget');
  const hullChoice=vehicleForRole('boat',cat),otherHull=vehicleForRole('boat',!cat);
  targetSelect.replaceChildren(option(hullChoice,'boat'),option(otherHull),
    ...selectableVehicles.filter(vehicle=>vehicle.role!=='boat').map(vehicle=>option(vehicle)));
  const takeoverButton=$('takeNpcControl');
  const takeoverStatus=$('takeNpcStatus');
  let parkedLocalBoat=false,parkedLocalDrone=false,parkedLocalSub=false,preparingFlightTakeover=false;
  let flightStandby;
  const parkedTargets={
    'local-boat':{vehicle:hullChoice,selection:'boat',available:()=>parkedLocalBoat},
    'local-drone':{vehicle:vehicleCatalog.drone,selection:'drone',available:()=>parkedLocalDrone},
    'local-sub':{vehicle:vehicleCatalog.sub,selection:'sub',available:()=>parkedLocalSub},
  };
  function npcControlTarget(id){
    if(!id)return;
    const duck=localDucks.get(id);
    if(duck)return {id,vehicle:vehicleCatalog.microduck,selection:'microduck',available:()=>duck!==microduck};
    if(Object.hasOwn(parkedTargets,id))return {id,...parkedTargets[id]};
    const target=remote.npc.controlTarget(id);
    if(!target)return;
    return {...target,selection:id,available:target.vessel?
      ()=>remote.npc.host&&!tender&&!sub?.seatedOnLift&&Boolean(npcTraffic?.ready(id,target.vessel)):
      ()=>!remote.npc.seat(id)};
  }
  const atCruiserHelm=()=>Boolean(motor&&!animalId&&!microduck&&!drone?.active&&!sub?.active);
  function canLeaveControl(target){
    if(sub?.active&&sub.seatedOnLift||tender&&!animalId&&!microduck)return false;
    if(!atCruiserHelm())return true;
    return !remote.lifts.local.rider&&(target.vessel||remote.npc.canSpawn('motorboat'));
  }
  function canTakeover(id){
    const target=npcControlTarget(id);
    return !!target&&target.available()&&Boolean(canLeaveControl(target));
  }
  function selectNpcOption({id,selection,vehicle,animal}){
    if(![...targetSelect.options].some(option=>option.value===selection)){
      const option=new Option(animal?animalLabel(animal):vehicle.label+' '+(gullIndex(id)+1),selection);
      if(animal)option.dataset.spawn='1';else option.dataset.gull='1';
      targetSelect.add(option);
    }
    targetSelect.value=selection;
  }
  function cameraTakeover(){
    const view=cameraMenu.value;
    if(view==='deck')return 'local-boat';
    if(view==='diverEyes')return animalKind()==='diver'?animalId:'diver';
    return view===animalKind()&&!flyingGull()?animalId:view;
  }
  function refreshTakeover(){
    const id=cameraTakeover(),hidden=!canTakeover(id);
    if(takeoverButton.hidden!==hidden)takeoverButton.hidden=hidden;
    if(!starting&&!hidden&&!flightStandby&&!preparingFlightTakeover&&npcControlTarget(id)?.vessel?.kind==='drone')
      prepareFlightStandby();
  }
  async function takeControl(id){
    const target=npcControlTarget(id);
    if(!target?.available()||!canLeaveControl(target))return;
    if(target.vessel){
      await takeVesselControl(target);
      return;
    }
    if(atCruiserHelm()){
      if(!remote.npc.parkVessel(outgoingVessel()))return;
      const state=rememberSettings(),link=vehicleLink(url,target.vehicle.id);
      state.view=undefined;state.orbit=undefined;state.map=false;state.npcTakeover=target.id;
      if(target.vehicle.id==='microduck')state.duckId=target.id;
      link.searchParams.delete('spawn');
      restartViewer(link,state,false,true);
      return;
    }
    selectNpcOption(target);
    await selectTarget(id);
    reportFleet(performance.now(),true);
    refreshTakeover();
  }
  takeoverButton.onclick=()=>{void takeControl(cameraTakeover());};
  let duckPatrolFactory;
  function releaseMicroduck(){
    if(!microduck)return;
    duckSong.value='off';
    const duck=microduck,route=microduckWalk.centerline,makePatrol=duckPatrolFactory;
    let patrol,rollers;
    duck.setController(frame=>{
      if(rollers!==duck.rollers){
        rollers=duck.rollers;
        patrol=makePatrol(route,Math.random,rollers);
      }
      return patrol.command(frame);
    });
    microduck=null;microduckId=undefined;
  }
  async function prepareDuckPatrol(){
    duckPatrolFactory??=(await import('./microduck-patrol.mjs')).boardwalkPatrol;
  }
  function leaveVesselToAutopilot(){
    if(drone?.active){
      parkedLocalDrone=true;
      holdGroundMission();
      drone.autoland(false);
      drone.takeoff(false);
      drone.raceNavigation(false);
      world?.set('racePilot',0);
      drone.station(...drone.position);
      drone.manual=false;
      cameraMenu.add(new Option('RDD2 drone · Position hold','local-drone'));
      return;
    }
    if(sub?.active&&!sub.seatedOnLift&&!sub.breached){
      parkedLocalSub=true;
      sub.manual=false;
      cameraMenu.add(new Option('Piccard Sub · Autopilot','local-sub'));
      return;
    }
    if(!model||!['boat','hobie','sloop'].includes(selectedRole))return;
    manual=!roomAllowsHelm;parkedLocalBoat=true;
    $('hobieController').value=manual?'manual':'vmg';
    model.set('manualHelm',Number(manual));
  }
  function outgoingVessel(){
    const started=remote.seaTime(world?.time??model.time,performance.now());
    if(drone?.active||parkedLocalDrone){
      const position=drone.position,{velocity,yaw}=drone.instruments(true);
      return {kind:'drone',started,patrolPose:[...position,yaw,Math.hypot(velocity[0],velocity[1])]};
    }
    if((sub?.active||parkedLocalSub)&&sub.frame){
      return {kind:'sub',started,patrolPose:[...sub.frame.position,sub.mesh.rotation.z,Math.hypot(...sub.frame.velocity.slice(0,2))]};
    }
    if(motor){
      const [east,north,up,,,yaw]=world.get('boatPose'),[,speed]=world.get('engine');
      return {kind:'motorboat',started,patrolPose:[east,north,up,yaw,Math.max(0,speed)]};
    }
    if(model&&(!animalId&&!microduck||parkedLocalBoat)){
      const [east,north,up,yaw,ve,vn]=model.getMany(['east','north','heave','heading','ve','vn']);
      return {kind:cat?'hobie':'sloop',started,patrolPose:[east,north,up,yaw,Math.hypot(ve,vn)]};
    }
  }
  function prepareFlightStandby(){
    if(flightStandby)return flightStandby;
    // Keep the receiving FMU ready at its initial communication point while the patrol owns motion.
    const lifetime=new AbortController();
    const cancel=()=>lifetime.abort();
    signal.addEventListener('abort',cancel,{once:true});
    const standby={lifetime,detach:()=>signal.removeEventListener('abort',cancel)};
    standby.ready=import('./world-view.mjs').then(({openWorld})=>openWorld('flight',Number($('seaState').value),undefined,1,{
      weatherBearing:ocean.U.bearing.value,wind:$('wind').valueAsNumber,warmSolver:true,
      raceCourse:raceCourseRuntime,signal:lifetime.signal,islandSolids:flightIslandSolids()
    }));
    void standby.ready.catch(()=>{standby.failed=true;standby.detach();lifetime.abort();});
    return flightStandby=standby;
  }
  async function takeVesselControl({id,vessel}){
    const pose=npcTraffic?.pose(id,vessel);
    if(!vessel||!pose||preparingFlightTakeover)return;
    if(vessel.kind!=='drone'){finishVesselControl(vessel,pose);return;}
    if(flightStandby?.failed)flightStandby=undefined;
    const {ready,lifetime,detach}=prepareFlightStandby();
    const previousSelection=targetSelect.value,previousDuck=microduck;
    preparingFlightTakeover=true;
    takeoverButton.disabled=true;
    takeoverStatus.value='Preparing RDD2 flight';
    takeoverStatus.hidden=false;
    let adopted=false;
    try{
      const next=await ready;
      const latest=npcTraffic?.pose(id,vessel);
      if(!latest?.flight||lifetime.signal.aborted||targetSelect.value!==previousSelection||microduck!==previousDuck||
        remote.npc.controlTarget(id)?.vessel!==vessel)return;
      await next.seedFlight(latest.flight,{
        windSpeed:$('wind').valueAsNumber,windBearing:ocean.U.bearing.value,seaState:Number($('seaState').value),epoch:Date.now()/1000
      });
      if(lifetime.signal.aborted||targetSelect.value!==previousSelection||microduck!==previousDuck||
        remote.npc.controlTarget(id)?.vessel!==vessel||!canLeaveControl({vessel}))return;
      detach();
      adopted=finishVesselControl(vessel,latest,{world:next,lifetime});
    }catch(error){
      if(!signal.aborted)takeoverStatus.value='RDD2 unavailable · '+error.message;
    }finally{
      flightStandby=undefined;
      detach();
      if(!adopted)lifetime.abort();
      preparingFlightTakeover=false;
      takeoverButton.disabled=false;
      if(takeoverStatus.value==='Preparing RDD2 flight')takeoverStatus.hidden=true;
    }
  }
  function finishVesselControl(vessel,pose,flightTakeover){
    if(!vessel||!pose||!remote.npc.takeVessel(vessel,outgoingVessel()))return;
    const {kind}=vessel,{x,y,z,yaw,ve,vn,heel,pitch}=pose;
    const state=rememberSettings(),link=vehicleLink(url,kind);
    link.searchParams.delete('spawn');
    if(remote.connected)joinRoomLink(link,roomName,preferredFleet);
    else link.searchParams.delete('join');
    state.view=undefined;state.orbit=undefined;state.map=false;
    delete state.toggles.helm;
    if(kind==='drone'){
      state.fields.flightMode='0';
      state.toggles.cutMotors=false;
    }
    if(kind==='sub'){
      state.subStart={position:[x,y,z],velocity:[ve,vn,0],heading:yaw};
    }else if(!flightTakeover){
      state.spawn={launchEast:x,launchNorth:y,launchHeading:yaw};
      if(kind==='hobie'||kind==='sloop')Object.assign(state.spawn,{
        launchSpeed:Math.hypot(ve,vn),launchHeel:heel,launchPitch:pitch
      });
      if(kind==='hobie')state.spawn.launchHeight=z;
    }
    if(animalId){remote.npc.release(animalId,true);animalId=undefined;}
    releaseMicroduck();
    restartViewer(link,state,false,true,flightTakeover);
    return true;
  }
  function changeVehicle(choice){
    if(signal.aborted)return;
    const link=vehicleLink(url,choice),online=$('multiplayer').getAttribute('aria-pressed')==='true';
    if(online)joinRoomLink(link,roomName,preferredFleet);
    else link.searchParams.delete('join');
    const state=rememberSettings();
    // Camera defaults follow the newly selected model.
    state.view=undefined;state.orbit=undefined;
    if(choice==='hobie')delete state.toggles.showCompass;
    const keepCruiser=Boolean(cruiserRuntime&&encounterStarted&&controlsEncounter());
    restartViewer(link,state,keepCruiser);
  }
  function restartViewer(link,state,keepCruiser=false,keepDucks=false,flightTakeover){
    const online=remote.connected;
    if(animalId)remote.npc.release(animalId);
    const phase=remote.seaTime(world?.time??model.time,performance.now());
    preserveCruiser=keepCruiser;
    preserveDucks=keepDucks;
    if(preserveCruiser){
      const simulation=cruiserRuntime.world;
      simulation.setAfterAdvance(null);simulation.clearQueued();
      simulation.set('throttleLever',0);simulation.set('helmLever',0);
      if(simulation.hasLandingLoad)simulation.set('droneLandingLoad',noLandingLoad);
      Object.assign(cruiserRuntime,{started:encounterStarted,session:encounterSession,cabinLit,anchorLowered,bilgeOn,
        radio,placeRadio,radioRequested,audio,lastImpact});
      if(motor){
        const degrees=Math.PI/180;
        cruiserRuntime.lamps=[Number(cruiserLampControls[0].checked),Number(cruiserLampControls[1].checked),
          degrees*$('lampYaw').value,-degrees*$('lampTilt').value];
      }
    }
    const carry={remote,npcTraffic,online,phase,seat,namedRoom,flightTakeover,cruiserRuntime:preserveCruiser?cruiserRuntime:null,chatOpen:chatPanel.open,
      chatMessages:[...chatLog.children].map(row=>row.cloneNode(true))};
    if(preserveDucks)Object.assign(carry,{localDucks,localDuckLifetimes,duckLifetime});
    if(sub?.seatedOnLift&&liftOwner&&state.liftOwner!==liftOwner)remote.lifts.abandon(liftOwner);
    if(motor&&!preserveCruiser)remote.lifts.setOwner(false);
    remote.detachView();
    lifetime.abort();
    history.replaceState(history.state,'',link);
    document.body.style.cssText=initialBodyStyle;
    for(const key of ['runtime','simTime','east'])delete document.body.dataset[key];
    // Keep the document radio playing as the vehicle view is replaced.
    for(const node of [...document.body.childNodes])if(node!==theme)node.remove();
    document.body.append(...viewerLayout.map(node=>node.cloneNode(true)));
    run(state,carry).catch(showStartupError);
  }
  function switchRaceRuntime(){
    const state=rememberSettings();
    if(model){
      const [launchEast,launchNorth,launchHeading,ve,vn,launchHeel,launchPitch,launchHeight]=
        model.getMany(['east','north','heading','ve','vn','heel','pitch','heave']);
      state.spawn={launchEast,launchNorth,launchHeading,launchSpeed:Math.hypot(ve,vn),launchHeel,launchPitch};
      if(cat)state.spawn.launchHeight=launchHeight;
    }else if(motor||tender){
      const [launchEast,launchNorth,,,,launchHeading]=world.get('boatPose');
      state.spawn={launchEast,launchNorth,launchHeading};
    }
    if(sub?.frame?.q){
      const [w,x,y,z]=sub.frame.q;
      state.subStart={position:sub.frame.position,velocity:sub.frame.velocity??[0,0,0],
        heading:Math.atan2(2*(w*z+x*y),1-2*(y*y+z*z))};
    }
    if(world?.flight&&drone?.active&&drone.position[2]>1){
      state.courseFlightStart={position:Array.from(drone.position),quaternion:Array.from(world.flight.get('quaternion')),
        velocity:Array.from(world.flight.get('estimatedVelocity')),angularVelocity:[0,0,0]};
    }
    restartViewer(url,state,false,true);
  }
  function resetNpcs(roster){
    const boundary=roster.raceStart>race.get('utc')?roster.raceStart:Math.floor(race.get('nextStart'));
    return remote.npc.reseed(remote.seaTime(world?.time??model.time,performance.now()),boundary,$('wind').valueAsNumber,roster);
  }
  function restoreNpcRoster(){
    if(saved?.npcs){resetNpcs(saved.npcs);saved.npcs=null;}
  }
  function rememberSettings(){
    const fields=Object.fromEntries(settingsFields.map(id=>{
      const field=$(id);
      return [id,field.type==='checkbox'?field.checked:field.value];
    }));
    fields.keyLayout=defaultKeyboardLayout;
    const active=id=>$(id).getAttribute('aria-pressed')==='true';
    return {fields,bearing:ocean.U.bearing.value,view:cameraMenu.value,sticks:stickPreference,
      toggles:Object.fromEntries(toggleSettings.map(id=>[id,active(id)])),
      panels:[...settingPanels()].map(panel=>panel.open),controls:hud.activePanel==='controls',settings:hud.activePanel==='settings',
      map:mapDialog.open,mast:!mastPanel.hidden,sonarTab:$('cruiserSonarPanel').dataset.view,
      orbit:cameras.snapshot(),
      paused:!running};
  }
  let resetting=false;
  async function resetSimulation(roomSlot,point,vehicle){
    if(resetting||signal.aborted)return;
    resetting=true;
    const state=rememberSettings();
    if(point)state.map=false;
    let slot=roomSlot;
    if(!point&&slot===undefined&&remote.npc.host){
      const npcReset=resetNpcs(remote.npc.roster());
      const fleetReset=remote.resetFleet();
      slot=fleetReset?.slot;
      await Promise.race([Promise.allSettled([npcReset,fleetReset?.sent]),
        new Promise(resolve=>setTimeout(resolve,800))]);
    }
    if(point?.liftRequest){
      state.liftRequest=point.liftRequest;state.paused=false;
    }else if(point?.drone){
      state.droneStart=entryPose(point).droneStart;state.paused=false;
    }else if(point?.diver){
      state.diverSpawn=entryPose(point).diverSpawn;state.paused=false;
    }else if(point?.sub){
      state.subStart=entryPose(point).subStart;
      state.liftOwner=point.afloat?undefined:point.liftId;
      state.paused=false;
      if(point.afloat)state.afloatOwner=point.liftId;
    }else if(point?.surface){
      state.spawn=entryPose(point).spawn;
    }else if(!point&&(model||motor)){
      const origin=model?sailingStart(cat):{launchEast:3,launchNorth:-15};
      if(slot!==undefined){
        const column=slot%5-2,row=Math.floor(slot/5);
        state.spawn={launchEast:origin.launchEast+18*column,launchNorth:origin.launchNorth-8-16*row};
      }else if(remote.hasPeers){
        const boats=remote.vessels(performance.now()).filter(v=>v.hull);
        for(let i=0;i<16&&!state.spawn;i++){
          const half=Math.ceil(i/2);
          const east=origin.launchEast+(i%2?1:-1)*half*18;
          const north=origin.launchNorth-(i>8?16:0);
          if(boats.every(v=>Math.hypot(east-v.x,north-v.y)>13))state.spawn={launchEast:east,launchNorth:north};
        }
      }
    }
    const target=targetSelect.value;
    const role=gullIndex(target)>=0?'gull':remote.npc.animals.get(target)?.kind??target;
    const changed=vehicle&&vehicle!==currentVehicle();
    const link=changed?vehicleLink(url,vehicle):role===selectedRole?url:vehicleLink(url,role==='boat'?(cat?'hobie':'sloop'):role);
    if(changed){
      state.view=undefined;state.orbit=undefined;
      if(vehicle==='hobie')delete state.toggles.showCompass;
    }
    if(point&&(vehicle==='drone'||vehicle==='agibot')){
      link.searchParams.delete('spawn');
      if(point.drone||point.agibot)link.searchParams.set('spawn',point.id);
    }
    restartViewer(link,state);
  }
  let loadingDrone;
  const flightControl=$('flightMode'),droneLights=$('droneLights');
  // RDD2 can also fly under an unmodified upstream firmware. The firmwares run on threads, which need a
  // cross-origin isolated page, so they fly on their own page, sitl/, with the build pinned for each, and
  // the game here stays as it is with the Modelica controller.
  const flightController=$('flightController');
  import('./sitl/pinned.mjs').then(({firmwareChoices})=>{
    flightController.append(...firmwareChoices().map(([name,build])=>new Option(name+' (wasm)',build)));
  }).catch(error=>console.warn('Firmware list unavailable',error));
  flightController.onchange=event=>{
    const build=event.target.value;
    if(build==='modelica')return;
    event.target.value='modelica';
    window.open(new URL('sitl/?build='+encodeURIComponent(build),location.href).href,'_blank','noopener');
  };
  const launchPadPosition=new T.Vector3();
  let takeoffPad;
  function syncDroneTrainingMode(){
    const policy=getAppliedDronePolicy(),acro=policy?.flightMode===2;
    const option=flightControl.querySelector('[value="acro-policy"]');
    option.hidden=option.disabled=!acro;
    if(!drone?.active)return;
    if(policy||flightControl.value==='acro-policy'){
      flightControl.value=acro?'acro-policy':'0';
      flightControl.onchange();
    }
  }
  function updateKeyboardLayout(){
    keyLayout.value=drone?.active?(flightControl.value==='2'?'mode2':droneKeyboardLayout):defaultKeyboardLayout;
  }
  function updateDroneLightSwitch(){
    const pressed=String(drone.lights);
    if(droneLights.getAttribute('aria-pressed')!==pressed)droneLights.setAttribute('aria-pressed',pressed);
  }
  droneLights.onclick=()=>{
    if(!drone?.active)return;
    drone.lights=!drone.lights;
    updateDroneLightSwitch();
  };
  function cycleFlightMode(){
    const modes=Array.from(flightControl.options).filter(option=>!option.disabled&&!option.hidden&&
      !(drone.disarmed&&option.value==='3'));
    flightControl.value=modes[(modes.findIndex(option=>option.selected)+1)%modes.length].value;
    flightControl.onchange();
  }
  function padTarget(pad){
    if(!pad)return;
    if(pad===course.committeeHelipad)course.setDeckPose();
    return pad.getWorldPosition(launchPadPosition).toArray();
  }
  function currentLaunchPad(){
    const position=drone.estimatedPosition;
    for(const pad of [course.committeeHelipad,shorePad]){
      const [x,y,z]=padTarget(pad);
      if(Math.hypot(position[0]-x,position[1]-y)<.85&&Math.abs(position[2]-z)<.55)return pad;
    }
  }
  flightControl.onchange=()=>{
    if(!drone)return;
    holdGroundMission();
    if(world?.hasControl('stationUp'))world.set('stationUp',5);
    const choice=flightControl.value,race=choice==='race',landing=choice==='3',takeoff=choice==='takeoff',auto=choice==='auto';
    if(landing&&drone.disarmed){flightControl.value='0';return;}
    if(landing&&!drone.hasAutoland){flightControl.value='0';return;}
    if(auto)drone.station(...drone.estimatedPosition);
    drone.manual=!race&&!auto;
    drone.raceNavigation(race);
    world?.set('racePilot',Number(race));
    drone.flightMode=choice==='acro-policy'?choice:race||landing||takeoff||auto?0:Number(choice);
    drone.autoland(landing);
    if(landing){landingCueTime=-Infinity;drone.landingCue([0,0,0,0,0,0]);}
    takeoffPad=takeoff&&!drone.disarmed?currentLaunchPad():undefined;
    if(world?.hasControl('droneStationHold'))world.set('droneStationHold',Number(takeoff&&!drone.disarmed));
    drone.takeoff(takeoff&&!drone.disarmed,padTarget(takeoffPad));
    updateKeyboardLayout();
    releaseControls();
    touchControls();
    $('view').focus({preventScroll:true});
  };
  function loadDrone(){
    loadingDrone??=import('./drone.mjs').then(({surveyDrone})=>surveyDrone(T,scene,world,helipadStart)).then(vehicle=>{
      drone=vehicle;
      droneArmed(!helipadStart);
      if(wreckSurvey&&(fullWorld||!packaged))drone.manual=false;
      if(!drone.manual)flightControl.value='race';
      else if(!['0','1','2'].includes(flightControl.value))flightControl.value='0';
      if(drone.manual)drone.flightMode=Number(flightControl.value);
    }).catch(error=>{loadingDrone=undefined;throw error;});
    return loadingDrone;
  }
  let automaticCut=false;
  function droneArmed(armed){
    if(!armed)holdGroundMission();
    drone.cut(!armed);
    $('cutMotors').setAttribute('aria-pressed',String(!armed));
    $('cutMotors').textContent=armed?'Disarm':'Arm';
  }
  $('cutMotors').onclick=()=>{
    if(!drone?.active)return;
    const cut=$('cutMotors').getAttribute('aria-pressed')!=='true';
    if(drone.landing||(cut&&drone.takingOff)){flightControl.value='0';flightControl.onchange();}
    automaticCut=false;
    droneArmed(!cut);
    if(!cut&&flightControl.value==='takeoff')flightControl.onchange();
  };
  let enteredSub=false,viewBeforeAnimal;
  async function selectTarget(takeId){
    scoreEpoch++;
    if(['hobie','sloop'].includes(targetSelect.value)){changeVehicle(targetSelect.value);return;}
    if(targetSelect.value==='agibot'){
      if(!agibotWalking)changeVehicle('agibot');
      return;
    }
    if(targetSelect.value==='microduck'){
      const id=localDucks.has(takeId)?takeId:microduckId??localDucks.keys().next().value;
      if(!id){changeVehicle('microduck');return;}
      if(duckPatrolFactory===undefined)await prepareDuckPatrol();
      if(signal.aborted||targetSelect.value!=='microduck')return;
      if(animalId){remote.npc.release(animalId,true);animalId=undefined;visitors.watch(null);}
      else if(!microduck&&takeId)leaveVesselToAutopilot();
      if(sub){sub.active=false;sub.mapGroup.visible=false;}
      drone?.select(false);
      if(!starting)releaseControls();
      if(microduckId!==id){
        releaseMicroduck();
        microduck=localDucks.get(id);microduckId=id;
        microduck.setController(null);
      }
      cameraMenu.value=id;
      document.querySelector('h1').textContent=duckLabel(id);
      if(!starting){
        cameraMenu.onchange();
        updateKeyboardLayout();
        $('cutMotors').hidden=$('flightKeys').hidden=true;
        touchControls();
      }
      $('view').focus({preventScroll:true});
      return;
    }
    const gull=gullIndex(targetSelect.value);
    if(gull>=0||remote.npc.animals.has(targetSelect.value)||['whale','shark','manta','diver'].includes(targetSelect.value)){
      if(takeId&&!animalId&&!microduck)leaveVesselToAutopilot();
      if(!animalId)viewBeforeAnimal=$('cameraDepth').value;
      releaseMicroduck();
      showSkipperView(false);
      if(sub){sub.active=false;sub.mapGroup.visible=false;}
      drone?.select(false);
      updateKeyboardLayout();
      $('cutMotors').hidden=$('flightKeys').hidden=true;
      animalId=targetSelect.value;
      const diverStart=animalId==='diver'?(saved?.diverSpawn??initial.diverSpawn):undefined;
      remote.npc.select(animalId,diverStart,true);visitors.watch(animalId);
      lastClaim=performance.now();lastInput=-Infinity;
      if(gull>=0){
        syncGullViews();$('cameraDepth').value=gull===0?'gull':'gull-'+(gull+1);
        document.querySelector('h1').textContent='Herring gull'+(gull===0?'':' '+(gull+1));
      }else{
        const animal=remote.npc.animals.get(animalId)??{id:animalId,kind:animalId};
        $('cameraDepth').value=animal.kind;document.querySelector('h1').textContent=animalLabel(animal);
      }
      if(!starting)releaseControls();
      else{keys.clear();keyboard.clear();analog.clear();}
      touchControls();refreshTakeover();$('view').focus();return;
    }
    if(animalId&&animalId!==targetSelect.value){
      remote.npc.release(animalId,true);animalId=undefined;visitors.watch(null);
      $('cameraDepth').value=viewBeforeAnimal??'deck';
    }
    if((['motorboat','whaler'].includes(targetSelect.value)&&mode!==targetSelect.value)||((packaged&&!fullWorld||motor)&&targetSelect.value!==selectedRole)){
      changeVehicle(targetSelect.value==='boat'?'hobie':targetSelect.value);
      return;
    }
    const returnedFromDuck=Boolean(microduck);
    releaseMicroduck();
    if(targetSelect.value==='boat'&&parkedLocalBoat){
      parkedLocalBoat=false;manual=true;
      $('hobieController').value='manual';
      model.set('manualHelm',1);
    }
    if(targetSelect.value==='drone'&&parkedLocalDrone){
      parkedLocalDrone=false;
      drone.manual=true;
      drone.flightMode=0;
      flightControl.value='0';
      cameraMenu.querySelector('[value="local-drone"]').remove();
      cameraMenu.value='deck';
    }
    if(targetSelect.value==='sub'&&parkedLocalSub){
      parkedLocalSub=false;
      sub.manual=true;
      cameraMenu.querySelector('[value="local-sub"]').remove();
      cameraMenu.value='onboard';
    }
    if(returnedFromDuck)$('cameraDepth').value='deck';
    keys.clear();keyboard.clear();analog.clear();helm();
    if(targetSelect.value==='drone'&&!drone){
      try{await loadDrone();}
      catch(error){
        if(targetSelect.value!=='drone')return;
        if(mode==='flight')throw error;
        targetSelect.title=error.message;targetSelect.value=sub?.active?'sub':'boat';
      }
      if(targetSelect.value!=='drone'&&drone)return;
    }
    if(sub)sub.active=targetSelect.value==='sub';
    if(sub?.active){
      if(!enteredSub){
        enteredSub=true;
        sub.manual=true;
        sub.seatedOnLift=Boolean(saved?.liftOwner);
        sub.mapVisible=$('sonarMap').checked;
        $('cameraDepth').value='onboard';
      }
    }
    if(!world && drone?.active && targetSelect.value!=='drone' && drone.manual){
      race.set('landingReaction',[0,0,0,0,0,0]);model.set('droneLoad',[0,0,0,0,0,0]);
    }
    if(targetSelect.value!=='drone')holdGroundMission();
    drone?.select(targetSelect.value==='drone');
    if(!starting&&drone?.active)syncDroneTrainingMode();
    updateKeyboardLayout();
    const flying=Boolean(drone?.active);
    $('view').focus({preventScroll:true});
    $('onboardOption').hidden=!sub?.active;
    $('droneFpvOption').hidden=$('droneDownOption').hidden=!flying;
    showSkipperView(targetSelect.value==='boat');
    const viewSelect=$('cameraDepth');
    for(const option of viewSelect.options){
      if(option.value==='keel'||option.value==='line')option.hidden=flying;
      option.disabled=option.hidden;
    }
    if(viewSelect.selectedOptions[0]?.disabled){
      viewSelect.value='deck';
    }
    $('flightKeys').hidden=!flying;
    document.querySelector('h1').textContent=vehicleForRole(targetSelect.value,cat)?.label??vesselConfig.label;
    touchControls();refreshTakeover();
  }
  targetSelect.value=selectedRole;targetSelect.disabled=false;targetSelect.onchange=()=>selectTarget();
  if(!joinRoomOnLoad&&!agibotWalking)restoreNpcRoster();
  if(fullWorld||(!packaged&&wreckSurvey))loadDrone().catch(error=>{targetSelect.title=error.message;});
  if(directControls.includes(initialTarget)){
    targetSelect.value=initialTarget;
    const target=saved?.npcTakeover&&npcControlTarget(saved.npcTakeover);
    if(target?.available())selectNpcOption(target);
    await selectTarget(target?.id);
    if(['drone','sub'].includes(initialTarget)&&targetSelect.value===initialTarget&&url.searchParams.get('view')==='fpv')$('cameraDepth').value=initialTarget==='sub'?'onboard':'fpv';
  }

  let lastDial=-Infinity;
  const requestedView=url.searchParams.get('view');
  if(requestedView==='planet'||Object.hasOwn(islandViews,requestedView))cameraMenu.value=requestedView;
  else if(motor&&Object.hasOwn(cruiserViews,requestedView))cameraMenu.value=requestedView;
  else if(targetSelect.value==='boat'){
    const useSkipper=skipperOption&&['ballast','trapeze-port','trapeze-starboard'].includes(requestedView);
    cameraMenu.value=useSkipper?skipperOption.value:'deck';
  }else if(animalKind()==='diver' && ['fpv','diverEyes'].includes(requestedView))cameraMenu.value='diverEyes';
  else if(Object.hasOwn(wildlifeDefaults,requestedView))cameraMenu.value=requestedView;

  function helm(){
    updateShaft();
    for(const draw of stickIndicators)draw();
    const fast=fastControl()&&!fineControl();
    drone?.input((a,b)=>axis(a,b,fast&&a.startsWith('Arrow')?1:motionGain()),fast);
    microduck?.setTouchDrive(analog.get('KeyW')??0,-(analog.get('KeyD')??0));
    const atHelm=!animalId&&!microduck&&!drone?.active&&!sub?.active,stick=pilotSticks(axis);
    if(tender)world.set('helmLever',atHelm?stick.yaw:0);
    const yaw=cat&&!keys.has('KeyA')&&!keys.has('KeyD')?heldRudder:stick.yaw;
    if(atHelm&&manual&&stick.throttle&&mainsheetTarget>=0)commandMainsheet(-1);
    if(atHelm&&!manual&&!roomAllowsSails&&mainsheetTarget<0)commandMainsheet(mainsheetPosition());
    model?.set('rudderInput',atHelm?yaw:0);model?.set('trimInput',atHelm?stick.throttle:0);
    drawCockpit();
  }
  const mapDialog=$('harborMap');
  let localChart,lastChart=-Infinity,mapOpener,chatOpener;
  const focusGame=()=>$('view').focus({preventScroll:true});
  let liftOwner=saved?.liftOwner,liftTime,seated;
  const mountFrame=new T.Object3D();
  function riderPose(boat,lift){
    mountFrame.position.set(boat.x,boat.y,boat.z);
    mountFrame.rotation.set(boat.heel,boat.pitch,boat.yaw,'ZYX');
    let pose=measuredPoseInCarrier(T,mountFrame,lift,boat);
    if(!pose){
      const p=liftPose(boat,lift.level,lift.goal,lift.rate);
      pose=[p.x,p.y,p.z,p.ve,p.vn,p.vu,...p.forward,...p.up,...p.omega];
    }
    return pose;
  }
  function setMount(boat,lift){
    const pose=riderPose(boat,lift);
    setHandoffPose(pose);
    seated={pose};
    if(!sub.seatedOnLift){
      sub.seatedOnLift=true;releaseControls();touchControls();
    }
  }
  function setHandoffPose(pose){
    // Modelica publishes a right-handed carrier frame and its world-space twist.
    applyRiderPose(T,sub.mesh,pose);
    const q=sub.mesh.quaternion;
    sub.hoist=[2,...pose.slice(0,6),Math.atan2(pose[7],pose[6])];
    sub.hoistQuaternion=[q.w,q.x,q.y,q.z];sub.hoistUp=pose.slice(9,12);sub.hoistAngularVelocity=pose.slice(12,15);
  }
  function unseat(drop){
    scoreEpoch++;
    if(drop?.pose)setHandoffPose(drop.pose);
    else if(drop?.carrier)setMount(drop.carrier,drop);
    if(seated||drop)sub.releaseMount();
    seated=null;liftOwner=null;sub.seatedOnLift=false;sub.manual=true;
    releaseControls();touchControls();
  }
  const moveLift=$('moveSternLift');
  remote.lifts.setOwner(Boolean(motor));
  moveLift.hidden=!motor;$('sternLiftStatus').hidden=!motor;
  moveLift.onclick=()=>remote.lifts.travel(1-remote.lifts.local.goal);
  function currentVehicle(){
    const target=targetSelect.value;
    if(target==='boat')return cat?'hobie':'sloop';
    if(gullIndex(target)>=0)return 'gull';
    return remote.npc.animals.get(target)?.kind??target;
  }
  function spawnPoints(vehicle=spawnForm.hidden?currentVehicle():spawnVehicle.value){
    const points=fixedSpawnPoints(vehicle);
    if(vehicle==='drone'){
      const pad=points.find(point=>point.id==='committee-pad');
      const [x,y,,yaw]=race.get('deckState');
      const offset=race.has('committeePadGeometry')?race.get('committeePadGeometry')[0]:committeePad.aft;
      pad.x=x+offset*Math.cos(yaw);pad.y=y+offset*Math.sin(yaw);
    }
    if(vehicle==='sub'||vehicle==='diver'){
      const now=performance.now();
      for(const player of remote.players()){
        if(player.model!=='motorboat')continue;
        const boat=remote.liftCarrier(player.id,now),lift=remote.lifts.remote.get(player.id);
        if(vehicle==='diver'){
          // Water entry to port, clear of the hull and davit throughout its travel.
          const x=boat?boat.x-3.8*Math.sin(boat.yaw):undefined,y=boat?boat.y+3.8*Math.cos(boat.yaw):undefined;
          points.push({id:'alongside-'+player.id,cruiser:true,diver:true,label:remote.playerName(player.id)+' · alongside cruiser',
            reason:boat?'':'Waiting for cruiser position',x,y,z:boat?ocean.sampleSurface(x,y)-.55:undefined,yaw:boat?boat.yaw-Math.PI/2:0});
          continue;
        }
        const reason=!boat?'Waiting for cruiser position':!lift?'Waiting for lift · refresh the cruiser if this persists':
          lift.rider&&lift.rider!==remote.npc.self?'Lift occupied':'';
        const phase=!lift?'':lift.level===0&&lift.goal===0?'lowered':lift.level===1&&lift.goal===1?'raised':lift.goal===1?'raising':'lowering';
        const [x,y,z]=boat?riderPose(boat,lift??{level:0}):[];
        points.push({id:'lift-'+player.id,liftId:player.id,phase,label:remote.playerName(player.id)+' · port hoist',sub:true,
          reason,x,y,z,yaw:boat?.yaw});
      }
    }
    return points;
  }
  const spawnForm=$('spawnForm'),spawnSelect=$('spawnPoint'),spawnStatus=$('spawnStatus');
  const spawnVehicle=$('respawnVehicle');
  spawnVehicle.replaceChildren(...selectableVehicles.map(vehicle=>option(vehicle)));
  const spawnHint=$('spawnHint'),spawnButton=spawnForm.querySelector('button');
  const liftHints={
    lowered:'The magnetic pickup is alongside. Launch into the water, or ask the skipper to recover Piccard to the deck cradle.',
    raising:'The hoist is recovering Piccard. Boarding now engages the pickup on Piccard’s frame plate.',
    lowering:'The hoist is launching. The magnet releases Piccard at water level.',
    raised:'The hoist is stowed. Board Piccard in the deck cradle.'
  };
  let spawnKey='',reservingSpawn=false,spawnRevision=0;
  let transferredLift=saved?.liftRequest?.id,joiningAtHoist=false;
  function listSpawns(points){
    const previous=spawnSelect.value;
    const key=JSON.stringify(points.map(p=>[p.id,p.label,p.reason,p.phase]));
    if(key!==spawnKey){
      const options=points.map(p=>{
        const option=new Option([p.label,p.phase,p.reason].filter(Boolean).join(' · '),p.id);
        if(p.liftId)option.dataset.arrival=p.phase==='lowered'?'afloat':'mounted';
        return option;
      });
      if(joiningAtHoist&&['sub','diver'].includes(spawnVehicle.value)){
        const prompt=new Option('Choose a cruiser…','choose-hoist');prompt.disabled=true;
        options.unshift(prompt);
      }
      if(previous&&previous!=='choose-hoist'&&!points.some(p=>p.id===previous))options.unshift(new Option('Previous spawn point unavailable',previous));
      spawnSelect.replaceChildren(...options);
      if(previous)spawnSelect.value=previous;
      spawnKey=key;
    }
    const point=points.find(p=>p.id===spawnSelect.value);
    const depth=(point?.sub||point?.diver)&&Number.isFinite(point.z)&&!point.liftId?Math.abs(point.z).toFixed(1)+' m deep':'';
    if($('mapSpawnDepth').textContent!==depth)$('mapSpawnDepth').textContent=depth;
    const seat=remote.npc.seat(spawnVehicle.value);
    const occupied=seat&&seat!==remote.npc.self;
    const hint=occupied?'Another player is controlling this animal. Choose another vehicle.':!point&&joiningAtHoist?(points.some(p=>(p.liftId||p.cruiser)&&!p.reason)?'Choose a cruiser below.':'Waiting for an available cruiser. You can also choose a dive site.') : !point?'Choose an available spawn point.':point.reason||liftHints[point.phase]||'';
    if(spawnHint.value!==hint)spawnHint.value=hint;
    spawnButton.disabled=reservingSpawn||Boolean(occupied)||!point||Boolean(point.reason);
    spawnButton.textContent=reservingSpawn?'Contacting skipper…':point?.phase==='lowered'?'Launch into water':point?.liftId?'Board hoist':'Respawn here';
  }
  function refreshSpawn(){
    spawnStatus.value='';listSpawns(spawnPoints());
  }
  spawnSelect.onchange=refreshSpawn;
  function resetSpawnPoint(){
    spawnSelect.replaceChildren();spawnKey='';lastChart=-Infinity;refreshSpawn();
  }
  spawnVehicle.onchange=()=>{resetSpawnPoint();localChart?.fit();};
  function openRespawn(){
    $('harborMapTitle').textContent='Respawn';
    if(spawnForm.hidden){
      spawnVehicle.value=currentVehicle();spawnForm.hidden=false;resetSpawnPoint();
    }
    if(!mapDialog.open)toggleMap();
    spawnVehicle.focus();
  }
  spawnForm.onsubmit=async event=>{
    event.preventDefault();
    if(reservingSpawn)return;
    const vehicle=spawnVehicle.value,id=spawnSelect.value,arrival=spawnSelect.selectedOptions[0]?.dataset.arrival;
    listSpawns(spawnPoints());
    if(spawnButton.disabled)return;
    let point=spawnPoints().find(p=>p.id===id);
    if(!point||point.reason){refreshSpawn();return;}
    if(point.liftId&&vehicle==='sub'&&currentVehicle()!=='sub'){
      await resetSimulation(undefined,{liftRequest:{id,arrival}},vehicle);return;
    }
    if(point.liftId){
      const owner=point.liftId,revision=spawnRevision;
      reservingSpawn=true;spawnVehicle.disabled=spawnSelect.disabled=true;refreshSpawn();
      const accepted=await remote.lifts.reserve(owner);
      point=spawnPoints().find(p=>p.id===id);
      reservingSpawn=false;spawnVehicle.disabled=spawnSelect.disabled=false;
      if(signal.aborted||!mapDialog.open||revision!==spawnRevision){
        if(accepted)remote.lifts.abandon(owner);
        if(!signal.aborted&&mapDialog.open)listSpawns(spawnPoints());
        return;
      }
      if(!accepted||!point||point.reason||arrival!==accepted){
        if(accepted)remote.lifts.abandon(owner);
        listSpawns(spawnPoints());
        spawnStatus.value=accepted?'Hoist position changed. Review its position and choose again.':'Boarding was unavailable. Check the hoist and try again.';
        return;
      }
      point.afloat=accepted==='afloat';
      if(transferredLift===id||joiningAtHoist){
        scoreEpoch++;
        const carrier=remote.liftCarrier(owner,performance.now(),true),lift=remote.lifts.remote.get(owner);
        if(!carrier||!lift){
          remote.lifts.abandon(owner);
          spawnStatus.value='Lost contact with the cruiser. Choose another spawn point.';return;
        }
        if(point.afloat){
          setHandoffPose(riderPose(carrier,lift));sub.releaseMount();
        }else{liftOwner=owner;setMount(carrier,lift);}
        sub.writeHoist();transferredLift=undefined;mapDialog.close();return;
      }
    }
    await resetSimulation(undefined,point,vehicle);
  };
  const mapCanvas=$('harborMapCanvas');
  function chooseMapPoint(id){
    if(reservingSpawn)return;
    openRespawn();
    spawnSelect.value=id;
    refreshSpawn();
    lastChart=-Infinity;
    mapCanvas.focus({preventScroll:true});
  }
  $('mapChooseSpawn').onclick=openRespawn;
  $('mapZoomOut').onclick=()=>localChart?.zoom(1/1.5);
  $('mapZoomIn').onclick=()=>localChart?.zoom(1.5);
  $('mapFit').onclick=()=>localChart?.fit();
  function toggleMap(){
    if(mapDialog.open){mapDialog.close();return;}
    mapOpener=document.activeElement;
    releaseControls();
    if(!localChart){
      localChart=harborMap(mapCanvas,island.userData.chartTerrain,race,$('harborMapRoster'),undefined,signal,()=>raceDefinition);
      chartNavigation(mapCanvas,localChart,chooseMapPoint,signal);
      import('./map-overlay.mjs').then(({mapOverlay})=>mapOverlay($,localChart)).catch(error=>console.warn('Map overlay unavailable',error));
    }
    lastChart=-Infinity;
    mapDialog.show();
    $('harborMapButton').setAttribute('aria-expanded','true');
    mapDialog.querySelector('form[method=dialog] button').focus({preventScroll:true});
  }
  function openChat(){
    if(!chatScope)return;
    if(!chatPanel.open)chatOpener=document.activeElement;
    chatPanel.open=true;
    chatInput.focus({preventScroll:true});
  }
  $('harborMapButton').onclick=toggleMap;
  function returnFocus(opener) {
    // Menu actions may have disappeared into the closed menu since opening.
    if(opener instanceof HTMLElement && opener!==document.body && opener.getClientRects().length)
      opener.focus({preventScroll:true});
    else focusGame();
  }
  on(mapDialog,'close',()=>{
    spawnRevision++;joiningAtHoist=false;spawnForm.hidden=true;
    $('harborMapTitle').textContent='Harbor chart';
    $('harborMapButton').setAttribute('aria-expanded','false');
    returnFocus(mapOpener);
  });
  on(mapDialog,'keydown',event=>{
    if(event.isComposing)return;
    if(event.key==='Escape'||(event.code==='KeyM'&&!event.target.closest('select,input,textarea'))){
      event.preventDefault();mapDialog.close();
    }
    // Arrow keys for the chart or a spawn selector must not steer the vehicle.
    event.stopPropagation();
  });
  chatButton.onclick=openChat;
  function closeChat(){
    chatPanel.open=false;hud.save('roomChat',false);
    returnFocus(chatOpener);
  }
  $('chatClose').onclick=closeChat;
  const keyboardHelp=$('keyboardHelp');
  function closeHelp(){
    keyboardHelp.open=false;
    keyboardHelp.querySelector('summary').focus({preventScroll:true});
  }
  $('closeKeyboardHelp').onclick=closeHelp;
  on(keyboardHelp,'keydown',event=>{
    if(event.key==='Escape'&&keyboardHelp.open&&!event.isComposing){
      event.preventDefault();event.stopPropagation();closeHelp();
    }
  });
  on(chatPanel,'focusin',releaseControls);
  on(chatPanel,'toggle',()=>{
    chatButton.setAttribute('aria-expanded',String(chatPanel.open));
    if(chatPanel.open){
      unread=0;chatBadge();
      chatLog.scrollTop=chatLog.scrollHeight;
    }else if(chatPanel.contains(document.activeElement))returnFocus(chatOpener);
  });
  on(chatPanel,'keydown',event=>{
    if(event.key==='Escape'&&!event.isComposing){
      event.preventDefault();
      closeChat();
    }
    event.stopPropagation();
  });
  function cycleCamera(){
    const views=agibotWalking?(agibotPreview?.views.keys()??[]):microduck?['microduck','islandTowel',...duckSlots.slice(1)]:animalId?(animalKind()==='diver'?['diver','diverEyes']:[]):sub?.active?['deck','onboard']:drone?.active?['deck','fpv']:
      motor?['deck',...Object.keys(cruiserViews)]:['deck','ballast','line','keel'];
    return cycleCameraOption(cameraMenu,views);
  }
  const chatSend=$('chatSend');
  chatInput.onkeydown=e=>{
    if(e.key==='Enter'&&!e.isComposing){
      e.preventDefault();
      if(!e.repeat)chatSend.requestSubmit();
    }
  };
  chatSend.onsubmit=async e=>{
    e.preventDefault();
    const draft=chatInput.value,message=draft.trim(),room=chatScope;
    if(!message||!room)return;
    chatInput.value='';
    if(await remote.sendChat(message)){
      if(chatScope===room){
        chatMessage(remote.playerName()+' (you)',message);
        $('chatStatus').value=remote.peerCount?'':(chatConnectionIssue||chatWaiting);
      }
    }else if(chatScope===room){
      if(!chatInput.value)chatInput.value=draft;
      $('chatStatus').value=remote.peerCount?'Message could not be sent.':(chatConnectionIssue||chatWaiting);
    }
  };
  let namesHeld=false,namesPinned=false;
  const playerNamesButton=$('showPlayerNames');
  function updatePlayerNames(){
    showNameplates=namesHeld||namesPinned;
    if(showNameplates)reportFleet(performance.now(),true);
    else nameplateEntries=[];
    nameplates.show(showNameplates);
    playerNamesButton.setAttribute('aria-pressed',String(showNameplates));
  }
  function releasePlayerNames(){
    if(!namesHeld)return;
    namesHeld=false;updatePlayerNames();
  }
  playerNamesButton.onclick=()=>{namesPinned=!namesPinned;updatePlayerNames();};
  on(window,'keydown',event=>{
    if(event.key!=='Tab'||event.shiftKey||event.ctrlKey||event.altKey||event.metaKey)return;
    if(![document.body,$('view')].includes(event.target)||starting||document.querySelector('dialog[open]'))return;
    event.preventDefault();
    if(!event.repeat){namesHeld=true;updatePlayerNames();}
  });
  on(window,'keyup',event=>{if(event.key==='Tab')releasePlayerNames();});
  on(window,'blur',releasePlayerNames);
  on(document,'visibilitychange',()=>{if(document.hidden)releasePlayerNames();});
  signal.addEventListener('abort',()=>nameplates.show(false),{once:true});
  on(window,'keydown',e=>{
    if(e.defaultPrevented||e.isComposing||e.repeat||e.altKey||e.ctrlKey||e.metaKey||chatPanel.contains(e.target)||
      e.target.isContentEditable||['INPUT','SELECT','TEXTAREA'].includes(e.target.tagName))return;
    if(e.key==='Enter'&&chatScope&&e.target.tagName!=='BUTTON')openChat();
    else if(e.code===actions.pause.key&&!e.shiftKey&&!document.querySelector('dialog[open]:not(.ground-station-side)'))$('play').click();
    else if(e.code==='KeyZ'&&!e.shiftKey&&drone?.active&&!document.querySelector('dialog[open]'))cycleFlightMode();
    else if(e.code===actions.cycleCamera.key){if(!cycleCamera())return;}
    else if(e.code==='Home')recenterView();
    else if(e.code==='KeyM')toggleMap();
    else if(e.key==='Escape'&&mapDialog.open)mapDialog.close();
    else return;
    e.preventDefault();
  });
  on(window,'keydown',e=>{
    if(e.defaultPrevented||!cat||targetSelect.value!=='boat'||chatPanel.contains(e.target)||
      e.altKey||e.metaKey||e.target.isContentEditable||['INPUT','SELECT','TEXTAREA'].includes(e.target.tagName))return;
    const gain=controlGain({fast:e.shiftKey,fine:e.ctrlKey});
    if(e.code.startsWith('Arrow')&&!freeCameraView())moveBallast(e.code,e.repeat?2*gain:gain);
    else if(e.code==='KeyR'||e.code==='KeyF'||Object.hasOwn(deckTrimKeys,e.code))moveDeckTrim(e.code,gain);
    else return;
    e.preventDefault();
  });
  const modifierKey=code=>code.startsWith('Shift')||code.startsWith('Control');
  const puppetKeys=new Set();
  let sharkMouth=0,sharkMouthTime,sharkMouthUntil=-Infinity;
  function auxiliaryControl(code,shift){
    if(animalId){
      if(!ownsAnimal())return;
      if(flyingGull()){
        if(code==='KeyC'||code==='Space')return 'gullCall';
      }else{
        if(animalKind()==='diver'&&code==='KeyX')return 'diverTorch';
        if(animalKind()!=='manta'&&animalKind()!=='diver'&&(code==='KeyX'||code==='KeyF'&&!wasd()))return 'animalFeed';
        if(animalKind()!=='diver'&&(code==='KeyC'||code==='Space'))return 'animalBreach';
      }
    }else if(drone?.active){
      if(code==='KeyC'&&shift)return 'cutMotors';
      if(code==='KeyX'&&!shift)return 'droneLights';
    }else if(sub?.active){
      return {KeyZ:'subLamp',KeyX:'sonarMap',KeyC:'showDvlRays'}[code];
    }else if(motor||tender){
      if(code==='KeyC'&&world.hasAnchor)return 'anchorSwitch';
      if(tender)return;
      if(code==='Space')return 'moveSternLift';
      return {KeyZ:'searchLamp',KeyX:'keelLamp'}[code];
    }else if(cat&&manual&&code==='KeyC')return 'easeTraveler';
  }
  on(window,'keydown',e=>{
    if(e.code==='Space'&&e.target.closest('summary,a,dialog,[role=button]'))return;
    const cruiserSlider=(motor||tender)&&!animalId&&e.target.type==='range'&&/^(Key[WASDQEZXC])$/.test(e.code);
    if(e.defaultPrevented||e.altKey||e.metaKey||chatPanel.contains(e.target)||e.target.isContentEditable||
      (!cruiserSlider&&['INPUT','SELECT','TEXTAREA'].includes(e.target.tagName)))return;
    if(cameraFlightKey(e.code,freeCameraView())){
      if(!document.querySelector('dialog[open]')&&!e.ctrlKey){
        selectCamera();
        cameraKeys.add(e.code);e.preventDefault();
      }
      return;
    }
    if(modifierKey(e.code)){
      keys.add(e.code);helm();return;
    }
    if(!e.ctrlKey&&animalKind()==='shark'&&ownsAnimal()&&!document.querySelector('dialog[open]')&&
       (e.code==='KeyX'||e.code==='KeyF'&&!wasd()||e.code==='Space'&&e.target.tagName!=='BUTTON')){
      e.preventDefault();
      puppetKeys.add(e.code);
      if(!e.repeat&&e.code!=='Space')$('animalFeed').click();
      return;
    }
    const auxiliary=e.ctrlKey||e.code==='Space'&&e.target.tagName==='BUTTON'||document.querySelector('dialog[open]')?
      undefined:auxiliaryControl(e.code,e.shiftKey);
    if(auxiliary){
      e.preventDefault();
      if(!e.repeat)$(auxiliary).click();
      return;
    }
    if(!manualSelected())return;
    const code=keyboardAxisKey(e.code,keyLayout.value,remote.npc.animals.get(animalId)?.learned?'learnedDiver':controlKind());
    if(!code)return;
    e.preventDefault();
    pressedMotion.set(e.code,code);keys.add(code);
    keyboard.press(code,performance.now());helm();
  });
  on(window,'keyup',e=>{
    if(puppetKeys.delete(e.code)){sharkMouthUntil=performance.now()+1250;return;}
    if(cameraKeys.delete(e.code))return;
    if(modifierKey(e.code)){keys.delete(e.code);helm();return;}
    const code=pressedMotion.get(e.code);
    if(!code)return;
    pressedMotion.delete(e.code);
    if([...pressedMotion.values()].includes(code))return;
    keys.delete(code);keyboard.release(code,performance.now());helm();
  });
  function releaseControls(){cameraKeys.clear();pressedMotion.clear();keys.clear();puppetKeys.clear();keyboard.clear();analog.clear();heldLever=undefined;helm();}
  keyLayout.onchange=()=>{
    releaseControls();touchControls();
    if(drone?.active){
      if(flightControl.value!=='2')droneKeyboardLayout=keyLayout.value;
    }else{
      defaultKeyboardLayout=keyLayout.value;
      saveKeyboardLayout(defaultKeyboardLayout);
    }
    focusGame();
  };
  on(window,'blur',releaseControls);
  on(document,'focusin',e=>{
    if(e.target.isContentEditable||e.target.closest('input,select,textarea,dialog')){
      cameraKeys.clear();
    }
  });

  $('hobieController').value='manual';
  $('hobieController').onchange=()=>{
    const controller=$('hobieController');
    if(controller.selectedOptions[0].disabled)controller.value='manual';
    manual=controller.value==='manual';
    model.set('manualHelm',Number(manual));
    keys.clear();keyboard.clear();analog.clear();touchControls();
  };
  $('helm').onclick=()=>{
    if(sub?.active){
      if(sub.seatedOnLift)return;
      sub.manual=!sub.manual;
    }
    else if(drone?.active){flightControl.value=drone.manual?'race':'0';flightControl.onchange();}
    else{
      if(!roomAllowsHelm)return;
      manual=!manual;
      if(cat)$('hobieController').value=manual?'manual':'vmg';
      model.set('manualHelm',Number(manual));
    }
    keys.clear();keyboard.clear();touchControls();
  };
  touchControls();
  for(const [id,input] of [['outhaul','outhaulInput'],['vang',cat?'downhaulInput':'vangInput']]){
    $(id).oninput=()=>{
      const value=$(id).valueAsNumber;
      $(id+'Set').value=value+'%';
      model?.set(input,value/100);
    };
    $(id).oninput();
  }
  const halyard=$('jibHalyard'),halyardControl=halyard.closest('.control-slider');
  halyardControl.hidden=!cat||!model.has('jibHalyardTension');
  halyard.oninput=()=>{
    $('jibHalyardValue').value=halyard.value+'%';
    if(!halyardControl.hidden)model.set('jibHalyardInput',halyard.valueAsNumber/100);
  };
  halyard.oninput();
  $('resetSimulation').onclick=openRespawn;
  $('play').onclick=()=>{
    running=!running;
    agibotPreview?.setPaused?.(!running);
    if(!running)feedingScore.reset();
    acc=0;prev=physicsWall=performance.now();
    if(!running)world?.clearQueued();
    $('play').textContent=running?actions.pause.label:actions.pause.activeLabel;
  };
  mountBrowserBevyHud({select:$('guiManager'),address:url,signal});
  function applyWind(w=+$('wind').value,bearing=manualWeatherBearing){if(world){world.set('windSpeed',w);world.set('windBearing',bearing);}else{windField.set('meanEast',w*Math.cos(bearing));windField.set('meanNorth',w*Math.sin(bearing));}ocean.U.wind.value=w;ocean.U.referenceWind.value=w;ocean.U.bearing.value=bearing;
    const knots=(w*knotsPerMetrePerSecond).toFixed(1)+' kn';
    $('windOut').value=knots;$('wind').setAttribute('aria-valuetext',knots);}
  $('wind').oninput=()=>{
    if(weatherSettings.controlled){
      const speed=$('wind').valueAsNumber,bearing=ocean.U.bearing.value;
      weatherSettings.override({east:speed*Math.cos(bearing),north:speed*Math.sin(bearing)});
    }else applyWind();
    remote.changeWeather('wind',Number($('wind').value));
  };
  let activeWeather, drivenWind=false, weatherSpeed, weatherBearingApplied;
  function sampleWeather(time){
    const controlled=weatherSettings.controlled;
    if(!controlled&&!drivenWind){
      activeWeather=undefined;
      return Infinity;
    }
    const state=weatherSettings.applyAt(time);
    if(!controlled){
      activeWeather=undefined;
      drivenWind=false;
      applyWind();
      weatherSpeed=weatherBearingApplied=undefined;
      return Infinity;
    }
    drivenWind=true;
    activeWeather=state;
    if(!state.derived)return state.next;
    const {bearing,speed}=state.derived;
    if(speed!==weatherSpeed||bearing!==weatherBearingApplied){
      weatherSpeed=speed;
      weatherBearingApplied=bearing;
      applyWind(speed,bearing);
    }
    return state.next;
  }
  const currentRain=()=>activeWeather?.values.rain??($('storm').checked?18:0);
  const currentSnow=()=>activeWeather?.values.snow??0;
  const stormWeather=()=>activeWeather?.derived?.storm??$('storm').checked;
  function sizeCanvas(){
    const pixelScale=oceanPixelRatio(profile,mobile,innerWidth,innerHeight,devicePixelRatio,resolution.scale);
    renderer.setDrawingBufferSize(innerWidth,innerHeight,pixelScale);
    if(!profile.skipCaptures)ocean.resizeCaptures(resolution.scale);
    camera.aspect=innerWidth/innerHeight;
    camera.updateProjectionMatrix();
  }
  // A resized canvas is blank, so its next frame is always drawn.
  function resize(){sizeCanvas();frames.clear();}
  resize();on(window,'resize',resize);
  const sprayPose=new Float64Array(6);
  const hullDisplay=displayPose(),flightDisplay=displayPose(),committeeDisplay=displayPose(),motorDisplay=motor?displayPose():null;
  const deckLocalDronePosition=new T.Vector3(),deckLocalDroneRotation=new T.Quaternion(),inverseDeck=new T.Quaternion();
  prev=performance.now();
  function updatePlayback(){
    const wasOnline=speedSelect.disabled;
    speedSelect.disabled=multiplayerButton.getAttribute('aria-pressed')==='true';
    const rate=speedSelect.disabled?1:Number(speedSelect.value);
    if(playbackRate===rate&&wasOnline===speedSelect.disabled)return;
    playbackRate=rate;
    if(rate!==1){timedLap=false;feedingScore.reset();}
    physicsWall=performance.now();acc=0;world?.clearQueued();
    statsStart=undefined;
    if(frameTest)finishTest('Test interrupted by a simulation speed change.');
    for(const duck of localDucks.values())duck.setClockRate(rate);
  }
  let pacedWildlife;
  function onlineBudget(seconds,limit,step,clock){
    const expired=Math.floor((seconds-limit+1e-9)/step);
    if(expired<=0)return seconds;
    performanceTimeline.expireSteps(clock,expired*step*1000,expired);
    return Math.max(0,seconds-expired*step);
  }
  function stepLimit(){
    for(const duck of registeredDucks){
      if(duck.failed){
        offlineProgress.remove(duck);registeredDucks.delete(duck);
      }
    }
    const wildlife=!speedSelect.disabled&&animalId&&!flyingGull()?animalId:undefined;
    const wildlifeTime=wildlife?visitors.frame(wildlife)?.[0]:undefined;
    if(pacedWildlife&&(pacedWildlife!==wildlife||!Number.isFinite(wildlifeTime))){
      offlineProgress.remove(pacedWildlife);pacedWildlife=undefined;
    }
    if(Number.isFinite(wildlifeTime)){
      if(pacedWildlife)offlineProgress.update(wildlife,wildlifeTime,worldClock.time);
      else{offlineProgress.add(wildlife,wildlifeTime,worldClock.time);pacedWildlife=wildlife;}
    }
    if(speedSelect.disabled||!registeredDucks.size&&!pacedWildlife)return Infinity;
    offlineProgress.update(worldClock,worldClock.time,worldClock.time);
    return offlineProgress.limit(worldClock);
  }
  function scheduleSplit(){
    if(world||splitTimer!==undefined||starting||!running||document.hidden||signal.aborted||acc<.01)return;
    if(model.time+.01>stepLimit()+1e-9)return;
    if(wakeTicks%10===0&&!waterFrame||sub?.active&&model.time>sub.completedTime+.25)return;
    // Let input, rendering and wave-worker callbacks run between batches. Once
    // caught up, the foreground frame clock resumes ownership without polling.
    splitTimer=setTimeout(()=>{
      splitTimer=undefined;
      try{advanceSplit(performance.now(),playbackRate>1?14:4);scheduleSplit();}
      catch(error){showPageError(error);}
    },0);
  }
  function advanceSplit(now,budget){
    // Keep complete 10 ms solver steps but yield between them for input and rendering.
    const elapsed=Math.max(0,(now-physicsWall)/1000);
    physicsWall=Math.max(physicsWall,now);
    if(starting||!running||document.hidden){acc=0;return;}
    const splitProfile=profilePhysics();
    const job=pagePhysics?.begin('step');
    const started=performance.now();
    let checkpoint=started,windMs=0,waterMs=0,boatMs=0,regattaMs=0,flightMs=0,contactMs=0,steps=0;
    let maxStepMs=0,maxStepTime;
    const elapsedPhase=()=>{
      if(!splitProfile)return 0;
      const at=performance.now(),duration=at-checkpoint;
      checkpoint=at;
      return duration;
    };
    acc=speedSelect.disabled?onlineBudget(acc+elapsed,.05,.01,'Split world'):
      Math.min(.1*playbackRate,acc+Math.min(.25,elapsed)*playbackRate);
    const deadline=performance.now()+budget;
    if(drone?.hasRotorWake)drone.wakeSources(remote.rotorWakes(drone.position,now,npcTraffic?.droneWakes));
    if(drone?.hasDroneContact)drone.contactTraffic(remote.droneContacts(drone.position,now,npcTraffic?.droneContactRows));
    if(drone)supplyDroneDecks(now);
    const limit=stepLimit();
    job?.phase('Traffic and deck inputs','input');
    while(acc>=.01&&model.time+.01<=limit+1e-9&&performance.now()<deadline){
      // One in-flight step. A slower device can display and accept controls
      // while the worker finishes, without dropping or reordering hull samples.
      if(wakeTicks%10===0&&!waterFrame)break;
      // Hold the other physical bodies close to the most recently observed
      // Piccard pose, including on first launch and while controls change.
      if(splitDive&&sub?.active&&model.time>sub.completedTime+.25)break;
      sampleWeather(model.time);
      if(splitProfile)checkpoint=performance.now();
      if(wakeTicks%25===0){
        if(drone){
          const [east,north]=drone.position;
          windField.set('droneEast',east);windField.set('droneNorth',north);
        }
        windField.set('east',model.get('east'));windField.set('north',model.get('north'));windField.advance(.25);
        const [strike,bearing,flash,travelE,travelN,droneWind,localEast,localNorth,field]=windField.getMany(
          ['thunderArrival','strikeBearing','strikeFlash','travelE','travelN','droneWind','localEast','localNorth','field']);
        if(stormWeather()&&lastThunder!==undefined&&strike>lastThunder)audio.thunder();
        lastThunder=strike;
        ocean.U.lightning.value.set(bearing,flash);
        ocean.U.cloudTravel.value.set(travelE,travelN);
        if(drone){drone.wind(droneWind);if(!drone.active&&sub?.frame)drone.station(sub.frame.estimate[0],sub.frame.estimate[1]);}
        model.set('windEast',localEast);model.set('windNorth',localNorth);ocean.updateWind(field);
        windPresentation.sample(wakeTicks,now);
        windMs+=elapsedPhase();
        job?.phase('Wind field','waves');
      }
      if(wakeTicks%10===0){
        lastWaveFrame=waterFrame;
        const {height,wake,incident,sections,strips,origin,period,load}=lastWaveFrame;
        waterFrame=null;
        race.set('wakeTile',height);race.set('driftEast',origin[0]);race.set('driftNorth',origin[1]);
        race.set('swellHeight',model.get('swellAmplitude'));
        race.set('mooringWind',windField.getMany(['meanEast','meanNorth']));
        race.set('mooringCurrent',model.getMany(['currentEast','currentNorth']));
        waveProfileStartedAt=splitProfile?performance.now():undefined;
        worker.postMessage({...waveInputs(),inspect:physicsEnabled,profile:splitProfile,
          windEast:windField.get('meanEast'),windNorth:windField.get('meanNorth')});
        const swimmer=localSwimmerWater();
        for(let j=0;j<12;j++)sections[j]+=swimmer[j];
        model.set('useSectionWater',1);model.set('previousWater',lastSections??sections);
        model.set('sectionWater',sections);model.set('waterStamp',model.time);lastSections=sections;
        model.set('waveHeight',incident[0]+swimmer[12]);model.set('wavePitch',-Math.atan(-Math.tan(incident[1])+swimmer[13]));model.set('waveRoll',Math.atan(Math.tan(incident[2])+swimmer[14]));
        model.set('wakeEast',load[0]);model.set('wakeNorth',load[1]);model.set('wakeYaw',load[2]);
        ocean.updateSpectrum(height,...origin,period,wake);
        if(strips)ocean.updateHullFoam(strips,model.time,model.get('surge'),cat);
        wavePresentation.sample(wakeTicks,now);
        waterMs+=elapsedPhase();
        job?.phase('Wave inputs and scene upload','waves');
      }
      wakeTicks++;
      // The loop's own checks since the last phase, so that they are not counted as the helm's.
      job?.phase('Step control','other');
      learnedHelm?.step(roomAllowsHelm&&roomAllowsSails&&!animalId&&!sub?.active&&!drone?.active&&(!cat||$('hobieController').value==='rl'));
      job?.phase('Helm policy','control');
      if(splitProfile)checkpoint=performance.now();
      const stepTime=splitProfile?model.time:0;
      model.advance(.01);
      const boatStepMs=elapsedPhase();
      job?.phase('FMI solve','solve');
      boatMs+=boatStepMs;
      if(boatStepMs>maxStepMs){maxStepMs=boatStepMs;maxStepTime=stepTime;}
      const raceTicks=cat?1:5;
      if(wakeTicks%raceTicks===0){
        race.set('east',model.get('east'));race.set('north',model.get('north'));
        const [fx,fy,mz]=model.get('committeeReaction');
        const landing=drone?.deckReaction??[0,0,0,0,0,0];
        race.set('landingReaction',[landing[0]+fx,landing[1]+fy,landing[2],landing[3],landing[4],landing[5]+mz]);
        if(cat&&race.has('racerBowRig')){
          const rig=model.get('rigContactCapsules');
          race.set('racerBowRig',[...rig.slice(20*7,22*7),...rig.slice(11*7,13*7)]);
        }
        race.set('racerState',[1,...model.getMany(['heading','heel','pitch','heave','ve','vn','yawRate','vertical','rollRate','pitchRate'])]);
        race.set('utc',weatherSettings.hasClock?weatherSettings.epoch+model.time:Date.now()/1000);race.advance(raceTicks*.01);
        regattaMs+=elapsedPhase();
        job?.phase('Regatta and mark contacts','solve');
      }
      if(drone && (drone.active||!drone.manual)){
        drone.deck(race.get('deckState'));drone.sailDeck(model.get('landingDeck'),cat);drone.step(.005);drone.step(.005);
        flightMs+=elapsedPhase();
        job?.phase('Drone input and FMI solve','solve');
      }
      const impact=race.get('racerLoad');
      const traffic=visitors.contacts();
      if(contactModel&&traffic.some((v,i)=>i%9===0&&v>0)){
        const [x,y,z,roll,pitch,yaw,ve,vn,turn]=model.getMany(['east','north','heave','heel','pitch','heading','ve','vn','yawRate']);
        contactModel.set('traffic',traffic);contactModel.set('articulation',visitors.animalJoints);contactModel.set('pose',[x,y,z,roll,pitch,yaw]);contactModel.set('velocity',[ve,vn,turn]);
        const load=contactModel.get('wrench');for(let i=0;i<6;i++)impact[i]+=load[i];
      }
      if(drone&&(drone.active||!drone.manual)){const load=drone.sailReaction;model.set('droneLoad',impact.map((v,i)=>v+load[i]));}
      else model.set('droneLoad',impact);
      contactMs+=elapsedPhase();
      job?.phase('Wildlife and contact loads','solve');
      acc-=.01;
      steps++;
    }
    const endMs=performance.now(),serviceMs=endMs-started;
    if(steps||serviceMs>=50){
      recordPhysics({kind:'Main-thread physics batch',time:model.time,steps,startMs:started,endMs,
        serviceMs,wallMs:serviceMs,...(splitProfile?{contacts:contactLoads(drone?.active?drone.contactTelemetry():undefined),
          profile:{solveMs:boatMs,maxStepMs,maxStepTime,maxStepSimMs:10,maxStepModel:vessel,
            phases:[['Boat FMI solve¹',boatMs],['Regatta and mark contacts¹',regattaMs],
              ['Drone input and FMI solve¹',flightMs],['Wildlife and contact loads',contactMs],
              ['Wind field',windMs],['Water outputs and scene upload',waterMs],
              ['Controls and batch overhead',Math.max(0,serviceMs-boatMs-regattaMs-flightMs-contactMs-windMs-waterMs)]]}}:null)});
    }
    // A batch has ten milliseconds for each solver step it advanced, as a world worker's batch has.
    if(steps){job?.phase('Record batch','io');job?.finish(steps*10);}
    if(splitProfile)return serviceMs;
  }
  let nextPeerContactPoll=-Infinity;
  function updatePeerContactInputs(now){
    if(!(model||motor)||!remote.needsTraffic(now>=nextPeerContactPoll))return;
    nextPeerContactPoll=now+50;
    const [east,north]=motor?world.get('boatPose'):model.getMany(['east','north']);
    peerCollisionSamples=remote.contacts(east,north);
    const plant=motor?world:model;
    plant.set('traffic',peerCollisionSamples);
    plant.set('trafficTilt',remote.contactTilts);
    if(hasSailRigInput('traffic'))remote.contactRigs.write(plant,'traffic');
  }
  function advanceWorld(now){
    const elapsed=Math.max(0,(now-physicsWall)/1000);
    physicsWall=now;
    if(starting||!running||(document.hidden&&!backgroundFlight()))return;
    const weatherQueued=(weatherSettings.controlled||weatherSettings.hasClock||drivenWind)&&world.queuedSteps>0;
    if(!weatherQueued)world.setEpochOrigin?.(weatherSettings.hasClock?weatherSettings.epoch:undefined);
    const weatherTime=world.time+.01*world.scheduledSteps;
    const nextWeather=weatherQueued?weatherTime:sampleWeather(weatherTime);
    const stride=world.stepTicks??1;
    const weatherSteps=stride*Math.max(0,Math.ceil((nextWeather-weatherTime)*100/stride-1e-7));
    const available=Math.min(weatherSteps,flightInputAvailableTicks(),
      Math.max(0,Math.floor((stepLimit()-world.time)*100+1e-7)-world.scheduledSteps));
    learnedHelm?.step(roomAllowsHelm&&roomAllowsSails&&!animalId&&!sub?.active&&!drone?.active&&(!cat||$('hobieController').value==='rl'));
    drone?.updatePolicy();
    if(frameTest?.headroom){
      // Count the offline harbor as well as the vehicle. Limit the lead
      // so contact inputs and animal poses stay close to the world clock.
      if(frameTest.simStart===undefined)return;
      const harbor=remote.npc.clock;
      const lead=frameTest.withWildlife?(world.time-frameTest.simStart)-(harbor-frameTest.harborStart):0;
      world.advance(Math.min(available,Math.max(0,Math.floor((.3-lead)*100)-world.scheduledSteps)),true);
      return;
    }
    const online=speedSelect.disabled,step=mode==='sailing'?.02:.01;
    acc=online?onlineBudget(acc+elapsed,.05,step,'World worker'):
      Math.min(offlineCatchUpSeconds*playbackRate,acc+elapsed*playbackRate);
    const readySteps=Math.min(available,Math.floor(acc/.01));
    if(readySteps>=step*100){
      updatePeerContactInputs(now);
      if((model||motor)&&npcTraffic?.refreshHobieContacts(remote.npc.habitat.vessels)){
        world.set('npcVessels',npcTraffic.contacts);
        world.set('npcTilt',npcTraffic.tilts);
        if(hasSailRigInput('scene'))npcTraffic.contactRigs.write(world,'scene');
      }
    }
    acc=Math.max(0,acc-world.advance(readySteps,false,playbackRate)*.01);
    if(online)acc=onlineBudget(acc,0,step,'World worker');
  }
  let lastEnvironment,lastThunder,padNightIntensity=0,moonlight=1;
  function updateLight(time,roomTime,drawSky){
    const sky=$('sky').value,storm=stormWeather(),environment=sky+'-'+storm;
    if(environment!==lastEnvironment||sky==='Cycle'||sky==='Clock'){
      const sunFromClock=sky==='Clock'?weatherSettings.applyAt(time).derived?.sun:undefined;
      const lighting=oceanLighting(sky,roomTime,storm,sunFromClock);
      ocean.U.sunDir.value.fromArray(lighting.sun);
      moonlight=lighting.moonlight;
      ocean.U.moonDir.value.copy(ocean.U.sunDir.value).multiplyScalar(-moonlight);
      ocean.U.storm.value=Number(storm);
      sun.position.copy(ocean.U.sunDir.value).multiplyScalar(30);
      sun.intensity=lighting.key;
      sun.color.set(lighting.color);
      hemi.intensity=lighting.fill;
      padNightIntensity=.65*(1-T.MathUtils.smoothstep(lighting.altitudeSine,-.02,.10));
      lastEnvironment=environment;
    }
    const aircraft=padNightIntensity?remote.drones.map(({group})=>group.position.toArray()):[];
    if(padNightIntensity){
      if(drone&&(drone.active||!drone.manual))aircraft.push(drone.position);
      for(const row of npcTraffic?.droneWakes??[])aircraft.push(row.slice(1,4));
    }
    course.setPadIllumination(padNightIntensity,aircraft);
    if(drawSky)ocean.updateSky(renderer,time,environment);
  }
  const noGo=model?.get('noGo');
  const waterStamp=()=>model?model.get('waterStamp'):world.get('waterStamp');
  let meshTime,observedBoat,observedBoatTime,lastCruiserHull,ribbonsInView;
  function currentBoatPose(time){
    if(observedBoatTime!==time){
      const pose=observeBoat(model);
      if(!pose.every(Number.isFinite))throw Error('Non-finite FMI state at '+time);
      observedBoat=pose;observedBoatTime=time;
    }
    return observedBoat;
  }
  const networkPoseKind=()=>animalId?selectedRole:targetSelect.value;
  function workerPublishesPose(kind){
    if(!world)return false;
    if(kind==='boat')return Boolean(model);
    if(kind==='drone')return Boolean(drone&&world.flight);
    if(kind==='sub')return Boolean(sub&&world.get('sub.position')&&!sub.seatedOnLift&&!sub.releasePending);
    return (kind==='motorboat'||kind==='whaler')&&Boolean(world.get('boatPose'));
  }
  function readPoweredState(){
    const engine=world.get('engine'),[rpm,speed,thrust,steering]=engine;
    const starterRemaining=Math.max(0,world.get('starterRemaining')??0);
    const idle=world.get('engineIdleTime'),idleLimit=world.get('engineOffAfter'),runningOutput=world.get('engineRunning');
    const engineRunning=runningOutput!==undefined?runningOutput>.5:idle!==undefined&&idleLimit!==undefined?
      idle<idleLimit-1e-7&&starterRemaining<1e-6:tender?rpm>45:undefined;
    const propellerWetFraction=world.get('propellerWetFraction')??world.get('propulsion.propellerWetFraction');
    return {engine,rpm,speed,thrust,steering,starterRemaining,engineRunning,propellerWetFraction,
      throttle:shaftCommand,anchorLowered,bilgeOn};
  }
  function cruiserNetworkState({rpm,steering,starterRemaining,engineRunning}){
    const rad=Math.PI/180;
    return [rpm,steering,Number(!cruiserPowerLost&&$('searchLamp').checked),Number(!cruiserPowerLost&&$('keelLamp').checked),
      rad*$('lampYaw').value,-rad*$('lampTilt').value,starterRemaining,engineRunning];
  }
  function publishMeasuredPose(now,time){
    const kind=networkPoseKind();
    if(!workerPublishesPose(kind)||!remote.poseDue(now,kind,time))return;
    const poseTime=time;
    if(kind==='boat'){
      const [ballastX,ballastY,mainCar,jibCar,ve,vn,yawRate]=model.getMany(
        ['ballastX','ballastY','mainCar','jibCar','ve','vn','yawRate']);
      remote.publishPose(now,{kind,cat,poseTime,s:currentBoatPose(time),
        extra:[cat?ballastX:0,cat?ballastY:0,mainCar,jibCar,ve,vn,yawRate,0],localRig:readLocalSailRig,sailView,
        mastRotation:hasMastRotation?model.get('mastRotation'):undefined});
      return;
    }
    const transform=networkVehiclePose;
    if(kind==='drone'||kind==='sub'){
      const [w,x,y,z]=world.get(kind==='drone'?'drone.quaternion':'sub.orientation');
      transform.position.fromArray(world.get(kind+'.position'));
      transform.quaternion.set(x,y,z,w);
      if(kind==='drone')remote.publishPose(now,{kind,poseTime,drone:transform,aircraft:drone});
      else remote.publishPose(now,{kind,poseTime,sub:transform,subRPM:world.get('sub.propellerRPM')});
      return;
    }
    const hull=world.get('boatPose'),engine=readPoweredState();
    transform.position.fromArray(hull);
    transform.rotation.set(hull[3],hull[4],hull[5],'ZYX');
    if(kind==='motorboat')remote.publishPose(now,{kind,poseTime,motor:transform,motorState:cruiserNetworkState(engine)});
    else remote.publishPose(now,{kind,poseTime,engineBoat:transform,engineBoatState:engine});
  }
  const wavePresentation=waterPresentation(100), seaPresentation=waterPresentation(200);
  const windPresentation=waterPresentation(250);
  let opticalTime,observedWall,simulationRate=1,previousSwellPhase,swellRate=0;
  let lastHullHeight,lastFieldTick=-1,lastSurfaceTick=-1,previousSurface;
  const measureButton=$('measureFrames'),frameResult=$('frameResult'),runStats=$('runStats');
  $('saveResponsiveness').onclick=async()=>{
    const fleet=await remote.diagnostics();
    if(signal.aborted)return;
    const data=new Blob([JSON.stringify({...diagnostics.snapshot(),performance:performanceTimeline.snapshot(),fleet},null,2)],{type:'application/json'});
    const download=document.createElement('a');
    download.href=URL.createObjectURL(data);download.download='ocean-responsiveness.json';download.click();
    setTimeout(()=>URL.revokeObjectURL(download.href),1000);
  };
  function updateRunStats(now,time){
    const hosted=animalId&&!flyingGull();
    const clock=agibotWalking?'agibot':microduck?microduckId:hosted?animalId:'local';
    if(agibotWalking)time=agibotPreview?.clock?.();
    else if(microduck)time=microduck.clock();
    else if(hosted)time=visitors.frame(animalId)?.[0];
    if(!Number.isFinite(time)){
      statsStart=undefined;runStats.textContent='Waiting for simulation updates';return;
    }
    if(statsStart===undefined || statsRunning!==running || clock!==statsClock || time<statsTime){
      statsClock=clock;
      statsStart=now;statsTime=time;statsFrames=0;statsRunning=running;
      runStats.textContent=running?'— FPS · —× real time':'— FPS · Paused';
      return;
    }
    statsFrames++;
    const seconds=(now-statsStart)/1000;
    if(seconds<1)return;
    const fps=(statsFrames/seconds).toFixed(1)+' FPS';
    const requested=playbackRate===1?'':` / ${playbackRate}× requested`;
    const observedRate=(time-statsTime)/seconds;
    const pacedRate=speedSelect.disabled?Math.min(1,observedRate):observedRate;
    if(speedSelect.disabled&&running&&observedRate>1.05)
      logResponsiveness({type:'published-sample-rate',observedRate,seconds,time,controlledClock:clock});
    runStats.textContent=fps+(running?' · '+pacedRate.toFixed(2)+'× real time'+requested:' · Paused');
    statsStart=now;statsTime=time;statsFrames=0;
  }
  const headroomButton=$('headroom');
  headroomButton.hidden=!world&&!microduck;
  measureButton.disabled=false;
  function finishTest(message){
    if(frameTest?.headroom){
      for(const duck of localDucks.values())duck.setClockRate(playbackRate);
      world?.clearQueued();physicsWall=performance.now();acc=0;
    }
    frameTest=null;measureButton.disabled=false;headroomButton.disabled=false;frameResult.textContent=message;
  }
  measureButton.onclick=()=>{
    if(!running){finishTest('Resume the simulation to measure frame rate.');return;}
    headroomButton.disabled=true;frameTest={gaps:[],quality:selector.value};
    measureButton.disabled=true;frameResult.textContent='Measuring for 15 seconds…';
  };
  headroomButton.onclick=()=>{
    if(!running||$('multiplayer').getAttribute('aria-pressed')==='true'){
      finishTest('Run the headroom test in an active offline simulation.');return;
    }
    const withWildlife=!microduck&&remote.npc.hasWildlife;
    if(withWildlife&&remote.npc.clock===undefined){finishTest('Waiting for the first wildlife update.');return;}
    frameTest={gaps:[],quality:selector.value,headroom:true,withWildlife,duck:microduck,
      controlledModel:vehicleForRole(targetSelect.value,cat)?.id};
    headroomButton.disabled=true;measureButton.disabled=true;
    frameResult.textContent='Running the offline simulation at full speed for 15 seconds…';
  };
  let hiddenAt;
  on(document,'visibilitychange',()=>{
    prev=physicsWall=performance.now();acc=0;world?.clearQueued();
    statsStart=lastPresentedAt=drawDeadline=undefined;
    resolution.pause();reflectionBudget.pause();
    if(document.hidden){
      hiddenAt=Date.now();
      releaseControls();
      if(frameTest)finishTest('Test interrupted while the page was hidden.');
    }else{
      if(hiddenAt!==undefined&&Date.now()-hiddenAt>5000)remote.recover();
      hiddenAt=undefined;
    }
  });
  function measureFrame(now,t){
    const test=frameTest;
    if(!running || selector.value!==test.quality){finishTest('Test interrupted. Resume with one performance setting and try again.');return;}
    if(test.headroom&&$('multiplayer').getAttribute('aria-pressed')==='true'){
      finishTest('Headroom test ended when multiplayer started.');return;
    }
    if(test.headroom&&(test.duck!==microduck||test.controlledModel!==vehicleForRole(targetSelect.value,cat)?.id)){
      finishTest('Headroom test ended when the controlled model changed.');return;
    }
    if(test.headroom&&!test.duck&&test.withWildlife!==remote.npc.hasWildlife){
      finishTest('Headroom test ended when the wildlife roster changed.');return;
    }
    if(microduck)t=microduck.clock();
    if(!Number.isFinite(t))return;
    if(test.start===undefined){
      test.start=test.last=now;test.simStart=t;test.harborStart=remote.npc.clock;
      test.workerStart=world?.workerMilliseconds;
      if(test.headroom)for(const duck of localDucks.values())duck.setClockRate(Infinity);
      return;
    }
    if(t<test.simStart){finishTest('Test interrupted when the simulation clock reset.');return;}
    test.gaps.push(now-test.last);test.last=now;
    const elapsed=(now-test.start)/1000;
    if(elapsed<15)return;
    const gaps=test.gaps.sort((a,b)=>a-b);
    const p95=gaps[Math.ceil(.95*gaps.length)-1];
    if(test.headroom){
      const worldRate=(t-test.simStart)/elapsed;
      const harborRate=test.withWildlife?(remote.npc.clock-test.harborStart)/elapsed:worldRate;
      const rate=Math.min(worldRate,harborRate);
      const rates=test.withWildlife?` · vehicle ${worldRate.toFixed(2)}× · wildlife ${harborRate.toFixed(2)}×`:'';
      const target=(test.duck||test.controlledModel==='hobie')?physicsHeadroomTargets[test.quality]:mobile?2:profile.target;
      finishTest(`${rate.toFixed(2)}× simulation headroom · ${target}× target${rates} · ${(gaps.length/elapsed).toFixed(1)} FPS · p95 ${p95.toFixed(1)} ms`);
      return;
    }
    const final=sharedViewport?.renderSize??renderer.domElement;
    const workerTime=world?world.workerMilliseconds-test.workerStart:0;
    const workerLoad=workerTime>0?' · physics worker '+Math.round(workerTime/(elapsed*10))+'% busy':'';
    const stalls=gaps.filter(gap=>gap>=100).length;
    const p99=gaps[Math.ceil(.99*gaps.length)-1],worst=gaps[gaps.length-1];
    finishTest(`${(gaps.length/elapsed).toFixed(1)} FPS · p95 ${p95.toFixed(1)} ms · p99 ${p99.toFixed(1)} ms · longest ${worst.toFixed(1)} ms · ${stalls} stalls ≥100 ms · ${((t-test.simStart)/elapsed).toFixed(2)}× real time · ${selector.selectedOptions[0].text} · ${final.width}×${final.height} final pixels${workerLoad}`);
  }
  speedSelect.onchange=()=>{
    url.searchParams.set('speed',speedSelect.value);history.replaceState(history.state,'',url);
    updatePlayback();
  };
  applyWind(initialWind,weatherBearing);
  if(saved){
    hud.openPanel(saved.settings?'settings':saved.controls?'controls':null);
    [...settingPanels()].forEach((pane,i)=>{if(typeof saved.panels[i]==='boolean')pane.open=saved.panels[i];});
    for(const id of toggleSettings){
      if(id==='cutMotors'&&helipadStart)continue;
      const button=$(id);
      const available=id==='helm'?(hasBoat&&!cat)||drone?.active||sub?.active:id==='cutMotors'?drone?.active:id==='cruiserChartFit'?motor:id!=='subLamp';
      const preference=saved.toggles[id];
      if(available&&!(id==='helm'&&sub?.active)&&typeof preference==='boolean'&&preference!==(button.getAttribute('aria-pressed')==='true'))button.click();
    }
    if(sub){
      $('subMode').onchange();
      $('sonarMap').onchange();
      if(sub.active&&saved.toggles.subLamp!==(lampButton.getAttribute('aria-pressed')==='true'))lampButton.click();
    }
    if(drone?.active)flightControl.onchange();
    if(motor){
      $('echoCamera').onchange();
      $('cruiserSonarRange').dispatchEvent(new Event('change'));
      $('cruiserSonarPanel').querySelector('[data-pane="'+(saved.sonarTab==='chart'?'chart':'sonar')+'"]').click();
    }
    if(saved.map)toggleMap();
    if(hasMastCameras&&saved.mast!==!mastPanel.hidden)mastButton.click();
    if(saved.paused)$('play').click();
    cameras.restore(saved.orbit,orbitKey(saved.view??'deck'));
  }
  updateDronePolicy=syncDroneTrainingMode;
  updateDronePolicy();
  let savedView=saved?.view;
  function restoreCamera(){
    if(savedView&&[...cameraMenu.options].some(option=>option.value===savedView&&!option.disabled)){
      cameraMenu.value=savedView;savedView=null;
      syncGullViews();
    }
  }
  restoreCamera();
  if(selectedRole==='microduck'||joinRoomOnLoad||carried?.online){
    reportStartup('Preparing MicroDuck graphics',.74);
    await warmDuckPrograms();
    signal.throwIfAborted();
  }
  let roomRequestedAt,roomOpenedAt;
  function joinForStartup(){
    roomRequestedAt=performance.now();
    void multiplayer(true).then(()=>{roomOpenedAt=performance.now();});
  }
  if(carried){
    remote.resumeClock(carried.phase-(world?.time??model.time));
    remote.attachView({scene,status:$('online'),weather,crew:$('crew'),laps,onImagingHit:playImagingHit,chat,onFinish:audio.finishGun,onKicked:removedFromFleet,onPresentationEffect:remotePresentationEffect});
    chatLog.append(...carried.chatMessages);
    if(chatScope)chatPanel.open=carried.chatOpen;
    npcTraffic?.attachView({scene,surface:npcSurface,windAt:ocean.sampleWind,race,incidentSea:npcIncidentSea,onError:npcError,onFinish:observeNpcFinish,diagnostics:npcDiagnostics});
    if(carried.online&&!remote.connected)joinForStartup();
    else{
      multiplayerButton.setAttribute('aria-pressed',String(carried.online));
      $('invite').hidden=!carried.online;advertiseFleet();fleetToolbar();
      updatePlayback();
    }
  }else if(joinRoomOnLoad)joinForStartup();
  else updatePlayback();
  remote.setResetHandler(resetSimulation);
  if(sub?.active){
    // Underwater FPV draws the fish and kelp into linear targets in both the
    // underwater pass and the view through the surface. Warm both programs
    // before a moving camera sees these materials for the first time.
    reportStartup('Preparing underwater scenery',.79);
    const habitat=await life.prepare(remote.npc.habitat.restock.length);
    const warmScene=new T.Scene();
    scene.traverseVisible(object=>{if(object.isLight)warmScene.add(object.clone(false));});
    const creatures=habitat.clone(true);
    creatures.traverse(object=>{object.visible=true;object.frustumCulled=false;});
    warmScene.add(creatures);
    const target=new T.WebGLRenderTarget(1,1);
    const previousTarget=renderer.getRenderTarget();
    try{
      renderer.setRenderTarget(target);
      for(const fog of [null,underwaterFog]){
        warmScene.fog=fog;
        await renderer.compileAsync(warmScene,camera);
        // Three discovers active uniforms and attributes on the first draw.
        renderer.render(warmScene,camera);
      }
    }finally{
      renderer.setRenderTarget(previousTarget);target.dispose();
      creatures.traverse(object=>{if(object.isInstancedMesh)object.dispose();});
    }
  }
  // Give the driver a real draw of the coast and both waterline passes before
  // the first camera change. compileAsync alone leaves texture uploads and
  // active attribute discovery until an object first enters the frustum.
  async function prepareCoast(){
    reportStartup('Preparing underwater view',.79);
    const textureSets=await Promise.all([diveTexturesReady,reefTexturesReady]);
    await boardwalk;
    for(const texture of textureSets.flat())renderer.initTexture(texture);
    const eye=camera.clone();
    const [east,north]=island.userData.chartTerrain.center;
    eye.position.set(east-13,north-13,ocean.U.tide.value);
    eye.lookAt(east,north,0);eye.updateMatrixWorld();
    reef.update(eye.position,0);
    const fog=scene.fog,background=scene.background,under=ocean.U.under.value,dome=ocean.dome.visible;
    try{
      await drawWaterCamera.preload();
      drawWaterCamera(scene,eye,{waterFog:underwaterFog,renderBelow,eyeHeight:0,band:.6});
      drawWaterCamera(scene,eye,{waterFog:underwaterFog,renderBelow,eyeHeight:-1});
      eye.position.z+=4;eye.lookAt(east,north,0);
      if(!profile.skipCaptures){
        const tier=captureTier();
        if(tier.captures)ocean.capture(renderer,eye,submergedScenery,bottom.geometry,tier.compact,tier.refraction);
      }
      drawWaterCamera(scene,eye,{waterFog:underwaterFog,renderBelow,eyeHeight:1});
    }finally{
      scene.fog=fog;scene.background=background;
      ocean.U.under.value=under;ocean.dome.visible=dome;
    }
  }
  if(url.searchParams.get('oceanBake')==='1'){
    await Promise.all([boardwalk,boardwalkAccessories]);
    const sceneAsset=async name=>{
      if(name==='contacts'){
        const [{layout,guards},walk]=await Promise.all([boardwalkAsset,openMicroduckWalk()]);
        return {layout:{...layout,towel:walk.terrain.layout.towel},roof:walk.terrain.roof,guards};
      }
      const origin={whaler:poweredHull?.group,mark:course.marks[0],committee:course.committee}[name];
      const roots=name==='harbor'?[island,shorePad,station?.group,boardwalkMesh,jetty,
        scene.getObjectByName('Boardwalk guards'),scene.getObjectByName('Island boardwalk accessories')]:[origin];
      return {roots,origin};
    };
    window.oceanBakeScene=sceneAsset;
    cleanup(()=>{if(window.oceanBakeScene===sceneAsset)delete window.oceanBakeScene;});
    return;
  }
  if(sub?.active)await prepareCoast();
  else if(sharedViewport?.selected||agibotWalking){
    // The first frames warm the selected island or WebGPU camera.
    reportStartup('Preparing the opening view',.79);
    await boardwalk;
  }else {
    reportStartup('Preparing surface view',.79);
    const target=new T.WebGLRenderTarget(1,1);
    const passes=[renderer.compileAsync(scene,camera),drawWaterCamera.preload()];
    try{
      if(!profile.skipCaptures){
        renderer.setRenderTarget(target);
        passes.push(renderer.compileAsync(scene,camera));
      }
    }finally{renderer.setRenderTarget(null);}
    try{await Promise.all(passes);}finally{target.dispose();}
  }
  if(sharedViewport?.selected){
    reportStartup('Preparing '+sharedViewport.label+' viewport',.79);
    await sharedViewport.ready();
  }
  const groundSpeed=raceGroundTrack(compass);
  let physicsTimer,courseTarget,courseDial,drawDeadline,appliedRaceStart=0;
  // The mast and cloth the player's own boat was last drawn with. Other players' copies are posed from it.
  let sailShape;
  const sailView=()=>sailShape;
  let firstWarmFrame,lastWarmFrame;
  const warmIntervals=[];
  function finishStartup(){
    if(document.hidden||sharedViewport?.selected&&!sharedViewport.presented)return;
    const now=performance.now();
    firstWarmFrame??=now;
    if(lastWarmFrame!==undefined){
      warmIntervals.push(now-lastWarmFrame);
      if(warmIntervals.length>5)warmIntervals.shift();
    }
    lastWarmFrame=now;

    // Wait for the next full scene renders, including water captures.
    const warm=agibotWalking||now-firstWarmFrame>=550 || (warmIntervals.length>=2&&
      Math.max(...warmIntervals)<=2*Math.min(...warmIntervals));
    // A new room may have no peers. Keep discovery running after the loading screen.
    const rosterReady=remote.npc.synchronized&&remote.visible>0&&(!npcTrafficLoad||npcTraffic);
    const joining=roomRequestedAt!==undefined&&now-roomRequestedAt<6500&&
      (roomOpenedAt===undefined||remote.connected&&now-roomOpenedAt<(remote.hasPeers?3200:1800)&&!rosterReady);
    if(joining){
      const wait=Math.min(1,(now-roomRequestedAt)/6500);
      reportStartup(remote.hasPeers?'Synchronizing multiplayer':'Joining multiplayer',.89+.10*wait);
    }else if(!warm){
      reportStartup('Preparing graphics',.79+.10*Math.min(1,(now-firstWarmFrame)/220));
    }else if(worker&&!waterFrame){
      reportStartup('Preparing water',.96);
    }else reportStartup('Ready',1);
    if(!warm||joining||worker&&!waterFrame)return;

    // The room keeps moving while the FMU loads. Seed a free launch at the
    // latest received fork pose just before the first local integration step.
    if(sub&&saved?.afloatOwner){
      const owner=saved.afloatOwner,boat=remote.liftCarrier(owner,now,true),lift=remote.lifts.remote.get(owner);
      if(boat&&lift){
        if(lift.rider===remote.npc.self){
          liftOwner=owner;setMount(boat,lift);
        }else{
          setHandoffPose(riderPose(boat,lift));
          sub.releaseMount();
        }
        sub.writeHoist();
      }
      delete saved.afloatOwner;
    }
    prev=physicsWall=now;acc=0;
    observedWall=now;opticalTime=undefined;
    statsStart=undefined;resolution.pause();
    starting=false;
    startupScreen.hidden=true;
    for(const node of startupControls)node.inert=false;
    $('view').focus({preventScroll:true});
    if(chooseEntryHoist){
      chooseEntryHoist=false;joiningAtHoist=true;
      openRespawn();
      const first=spawnPoints(spawnVehicle.value).find(p=>(p.liftId||p.cruiser)&&!p.reason);
      spawnSelect.value=first?.id??'choose-hoist';
      refreshSpawn();spawnSelect.focus();
    }else if(sub&&saved?.liftRequest){
      const {id,arrival}=saved.liftRequest;delete saved.liftRequest;
      openRespawn();spawnVehicle.value='sub';resetSpawnPoint();
      const option=Array.from(spawnSelect.options).find(o=>o.value===id);
      if(option){
        spawnSelect.value=id;refreshSpawn();
        if(!spawnButton.disabled&&option.dataset.arrival===arrival)spawnForm.requestSubmit();
        else spawnStatus.value='The hoist changed while Piccard was loading. Check its status before boarding.';
      }else spawnStatus.value='The cruiser left while Piccard was loading. Choose another spawn point.';
    }
  }
  let previousSailSide;
  function draw(now){
    if(signal.aborted)return;
    // Keep a 60 Hz deadline across refresh rates. If a frame missed a
    // whole period, reset phase instead of rendering catch-up frames.
    drawDeadline??=now;
    // Track small refresh-clock drift (e.g. 59.94 Hz) without alternating
    // between one and three refreshes when timestamps straddle the deadline.
    if(Math.abs(now-drawDeadline)<.5)drawDeadline=now;
    // A frame is due only once the GPU has room for it.
    if(now<drawDeadline||!frames.ready()){requestAnimationFrame(drawFrame);return;}
    const scheduledAt=drawDeadline;
    const missedSlots=Math.max(0,Math.floor((now-scheduledAt)/renderInterval));
    drawDeadline+=renderInterval;
    if(drawDeadline<=now)drawDeadline=now+renderInterval;
    const drawStartedAt=performance.now();
    const probe=!starting&&!document.hidden&&(performanceTimeline.active||diagnostics.monitor)?renderDiagnostics:null;
    let inlinePhysicsMs,frame,renderContext,waveFieldMs,npcDrawMs=0,wildlifeDrawMs=0,networkFrameMs=0;
    if(!starting&&!document.hidden){
      const gapMs=drawStartedAt-(lastPresentedAt??drawStartedAt);
      frame={type:'render-gap',gapMs,budgetMs:renderInterval,startMs:lastPresentedAt,scheduledAt,
        missedSlots,deadlineLateMs:Math.max(0,drawStartedAt-scheduledAt-missedSlots*renderInterval),
        endMs:drawStartedAt,previousDrawMs:lastDrawMs,callbackDelayMs:drawStartedAt-now,time:worldClock.time,running};
      if(gapMs>=2*renderInterval)logResponsiveness(frame);
      performanceTimeline.frame(frame);
      lastPresentedAt=drawStartedAt;
    }
    try{
      probe?.begin(drawStartedAt);
      if(cat)boat?.setSailNumber(remote.fleetNumber());
      if(keyboard.active){keyboard.advance(now);helm();}
      if(!world)updatePeerContactInputs(now);
      if(now>=raceTick){
        raceTick=now+50;
        if(raceCourseRuntime!==Boolean(remote.npc.habitat.raceCourse)){
          switchRaceRuntime();
          return;
        }
        courseEditor.hidden=remote.connected&&!remote.npc.host;
        const definition=remote.npc.habitat.raceCourse;
        if(definition!==raceDefinition){
          raceDefinition=definition;
          for(const [field,value] of Object.entries(courseInputs(definition)))coursePlant.set(field,value);
          appliedCourseFrame=undefined;
          coursePlant.set('useFleetCourse',0);
          lastLaps.clear();
          courseKey=definition?JSON.stringify(definition):'';
          const key=courseKey;
          if(key)void sha256Hex(new TextEncoder().encode(key)).then(hash=>{
            if(courseKey===key)laps.setCourse(hash.slice(0,24));
          });
          else laps.setCourse('');
        }
        const sharedCourse=remote.syncCourse(now,race);
        if(sharedCourse!==appliedCourseFrame&&(world?world.hasControl('useFleetCourse'):race.has('useFleetCourse'))){
          appliedCourseFrame=sharedCourse;
          const courseModel=world??race;
          if(sharedCourse){
            const buoyCount=race.has('activeBuoys')?raceBuoyFrameSize:classicBuoyFrameSize;
            courseModel.set('fleetBuoys',sharedCourse.subarray(0,buoyCount));
            courseModel.set('fleetCommittee',sharedCourse.subarray(raceBuoyFrameSize));
          }
          courseModel.set('useFleetCourse',Number(Boolean(sharedCourse)));
        }
        if(cat&&(world?world.hasControl('collisionRank'):model?.has('collisionRank')))
          (world??model).set('collisionRank',remote.collisionRank());
        const start=remote.npc.habitat.raceStart??0;
        if(start!==appliedRaceStart){
          appliedRaceStart=start;
          if(world)world.set('raceStart',start);
          else race.set('raceStart',start);
          lastCountdown=null;
          if(model)resetPenalties();
        }
        const utc=race.get('utc'),sceneryTime=world?.time??model.time;
        const raceClass=animalId?animalKind():drone?.active?'RDD2':sub?.active?'sub':tender?'whaler':motor?'motorboat':vessel;
        const roomScope=remote.npc.session;
        if(scoreRoom!==roomScope){scoreRoom=roomScope;lastLaps.clear();lastReportedFinish=0;}
        const controlled=(!animalId||ownsAnimal())&&(!sub?.active||!sub.seatedOnLift&&!sub.breached);
        const sharkRacer=raceClass==='shark'&&controlled;
        const policyName=sharkRacer?sharkController.selectedOptions[0]?.text:undefined;
        const identity=[roomScope,scoreEpoch,animalId??raceClass,controlled,start,sharkRacer?sharkController.value:'',courseKey].join('/');
        const separate=Boolean(animalId||sub?.active||drone?.active&&mode!=='flight');
        let racer,trajectoryTime,heading,speed,velocity,droneNav,swimmerPosition;
        if(animalId){
          const frame=visitors.frame(animalId),offset=flyingGull()?0:raceClass==='whale'?17:['manta','diver'].includes(raceClass)?1:9;
          if(frame){
            racer=[frame[offset],frame[offset+1]];
            if(!flyingGull())swimmerPosition=[...racer,frame[offset+2]];
            heading=frame[raceClass==='diver'||raceClass==='manta'?7:offset+3];
            trajectoryTime=flyingGull()?remote.npc.habitat.time:frame[0];
          }
        }else if(sub?.active){
          const frame=sub.frame;racer=frame?.position;trajectoryTime=frame?.time;
          if(frame?.q){compass.set('quaternion',frame.q);heading=compass.get('attitudeHeading');}
        }
        else if(drone?.active){
          racer=drone.position;droneNav=drone.instruments(true);heading=droneNav.yaw;velocity=droneNav.velocity.slice(0,2);
        }else if(motor||tender){
          racer=world.get('boatPose');heading=racer[5];speed=world.get('engine')[1];
        }else if(model){
          const [east,north,yaw,ve,vn]=model.getMany(['east','north','heading','ve','vn']);
          racer=[east,north];heading=yaw;velocity=[ve,vn];
        }
        if(velocity){compass.set('velocity',velocity);speed=compass.get('speed');}
        const scorer=separate?roleRace.sample(identity,controlled?racer:null,sceneryTime,utc,start,
          ()=>raceCoursePoints(race),trajectoryTime,()=>raceGateEnds(race),raceDefinition?()=>{
            const frame=raceCourseFrame(race,{following:true});
            if(!frame)return courseInputs(raceDefinition);
            return {...courseInputs(raceDefinition),useFleetCourse:1,
              fleetBuoys:frame.subarray(0,raceBuoyFrameSize),fleetCommittee:frame.subarray(raceBuoyFrameSize)};
          }:undefined):race;
        if(!separate)roleRace.reset();
        const attempt=identity+'/'+roleRace.generation;
        if(attempt!==scoreIdentity){scoreIdentity=attempt;lapStartedHere=false;}
        if(drone?.active&&flightControl.value==='race'&&separate&&scorer)drone.station(...scorer.get('pilotTarget'));
        if(!world&&model&&!manual)model.set('raceGoal',[1,...race.get('pilotTarget')]);
        const left=Math.ceil(race.get('countdown')),stage=scorer?.get('stage')??0;
        if(lastCountdown!==null&&lastCountdown<5&&left>295)audio.signal();
        lastCountdown=left;const label=left>298&&stage>0?'START':Math.floor(left/60)+':'+String(left%60).padStart(2,'0');
        course.update(label,raceDefinition);$('countdown').textContent=label;
        const lap=scorer?.get('lapTime')??0;
        const tenths=Math.round(lap*10);
        const timer=lapClock(tenths);
        laps.select(raceClass);
        const normalSpeed=playbackRate===1&&!frameTest?.headroom;
        if(!controlled||!normalSpeed)lapStartedHere=false;
        else if(scorer&&stage<=1)lapStartedHere=true;
        if(stage<2||!normalSpeed)timedLap=normalSpeed;
        const sailing=hasBoat&&!animalId&&!sub?.active&&!drone?.active;
        if(sailing)observePenalties(stage);
        const eligible=Boolean(scorer&&controlled&&lapStartedHere&&timedLap&&(!sailing||!penaltyTurns));
        laps.observe(stage,lap,remote.playerName(),eligible,policyName);
        const hunter=animalId&&['shark','whale','manta'].includes(raceClass)?remote.npc.animals.get(animalId):null;
        feedingReadout.hidden=!hunter;
        if(hunter){
          const hunterKey=[roomScope,laps.roomEpoch,animalId,policyName,controlled].join('/');
          if(feedingIdentity!==hunterKey){feedingIdentity=hunterKey;feedingScore.reset();}
          const result=feedingScore.sample(remote.npc.habitat.time,hunter.caught??0,running&&(!controlled||normalSpeed));
          if(controlled&&result?.improved)laps.recordFeeding(raceClass,result.best,remote.playerName(),policyName);
          const best=controlled?laps.bestFeeding(raceClass,policyName):(result?.best??0);
          const summary=(result?.count??0)+' fish eaten in last 5 min · Best '+best;
          if(feedingReadout.textContent!==summary)feedingReadout.textContent=summary;
        }else if(feedingIdentity!==undefined){feedingIdentity=undefined;feedingScore.reset();}
        const heat=scorer?.has('heatStart')?scorer.get('heatStart'):undefined;
        const finished=stage===5&&scorer.has('finishUtc')?scorer.get('finishUtc'):0;
        if(sailing&&eligible&&finished>lastReportedFinish){
          remote.recordFinish(heat,finished);lastReportedFinish=finished;
        }
        if(stage===5&&eligible)lastLaps.set(raceClass,timer);
        const lastLap=lastLaps.get(raceClass);
        let cue=!scorer?'Waiting for controlled position':scorer.has('earlyStart')&&scorer.get('earlyStart')?'Over early · Return behind the start line':
          ['Wait for start','Cross upwind','Mark 1','Mark 2','Cross finish downwind','Finished'][stage];
        courseTarget=racer?compassWaypoint(compass,racer,raceTargetPoint(race,stage,raceDefinition,
          scorer?.has('courseLeg')?scorer.get('courseLeg'):undefined)):null;
        const waterFlow=swimmerPosition?sampleActorCurrents([swimmerPosition])?.[0]??[.2,.04,0]:undefined;
        const measured=groundSpeed(identity,swimmerPosition??racer,trajectoryTime??sceneryTime,waterFlow);
        courseDial=Number.isFinite(heading)?{heading,boatSpeed:speed??measured,droneNav,
          speedLabel:animalId?'Speed':sailing||motor||tender?'Boat speed':'Ground speed',
          timing:raceClock(stage,left,scorer?.get('elapsed')??0,utc-(heat??Math.max(start,race.get('nextStart')-300)),Boolean(scorer?.has('earlyStart')&&scorer.get('earlyStart')),
            Boolean(remote.connected||start>0))}:null;
        if(courseTarget && (drone?.active || stage===2 || stage===3)){
          if(raceDefinition)cue=courseTarget.label;
          cue+=' · '+courseTarget.bearing+' · '+Math.round(courseTarget.range)+' m';
        }
        const {code,bearing,labels}=raceCourseNotice(race,raceDefinition);
        const courseLabel=code+' · First leg '+bearing+' · '+labels.join(' – ');
        if($('raceCourse').textContent!==courseLabel)$('raceCourse').textContent=courseLabel;
        $('raceStatus').textContent=cue+(stage>=2?' · Lap '+timer:lastLap?' · Last lap '+lastLap:'');
        const raceSummary=stage>=2?'Lap '+timer+' · '+cue:(label==='START'?'Start':'Start in '+label)+' · '+cue;
        if(raceReadout.textContent!==raceSummary)raceReadout.textContent=raceSummary;
        const winner=sailing?remote.raceWinner(heat):null;
        const winnerLine=$('raceWinner');
        const winnerLabel=winner?'First across · '+winner.name:'';
        if(winnerLine.textContent!==winnerLabel)winnerLine.textContent=winnerLabel;
        winnerLine.hidden=!winner;
        // Four times a second: tell the fleet where this boat stands, and bring the lists under the clock up to date if they show.
        if(now-raceListsAt>=250){
          raceListsAt=now;
          const names=legNames(labels),ownLeg=scorer?.has('courseLeg')?scorer.get('courseLeg'):undefined;
          const own=scorer&&heat!==undefined?{heat,stage,leg:currentLeg(stage,names.length,ownLeg),range:courseTarget?.range,lap:tenths}:null;
          remote.setRaceLeg(own&&sailing?packRaceLeg(own):null);
          if(racePanel.open&&racePanel.dataset.hudDismissed!=='true'&&$('raceDetail').open){
            const racers=own?[{...own,name:remote.playerName(),self:true,turns:sailing?penaltyTurns:0}]:[];
            for(const peer of remote.players())if(peer.raceLeg)racers.push({...peer.raceLeg,name:peer.name,turns:peer.penalty});
            for(const i of remote.npc.habitat.vessels.keys()){
              const id='npc-'+(i+1),status=npcTraffic?.raceStatus?.(id);
              if(!status)continue;
              const mark=raceTargetPoint(race,status.stage,raceDefinition,undefined);
              racers.push({name:remote.npcName(id),heat:status.heatStart,stage:status.stage,leg:currentLeg(status.stage,names.length),
                range:mark&&Number.isFinite(status.east)?Math.hypot(mark.x-status.east,mark.y-status.north):undefined,
                lap:Math.round(status.lapTime*10),turns:status.penalty});
            }
            raceLists.update({sequence:startSequence(left,stage,Boolean(scorer?.has('earlyStart')&&scorer.get('earlyStart'))),
              legs:legRows(stage,labels,ownLeg,courseTarget),order:positions(racers),legLabels:names,fouls:foulRows(penaltyCalls,penaltyDegrees)});
          }
        }
      }
      const denseFleet=remote.npc.habitat.vessels.length>=3;
      // Preserve thin rigging and water highlights at the selected desktop High resolution.
      // This frame draws the resized canvas.
      if(frame?.gapMs>0&&resolution.sample(frame))sizeCanvas();
      const frameSeconds=Math.max(0,Math.min(.22,(now-prev)/1000));prev=now;
      // Encode incoming fields against the surface at this draw time. At
      // lower frame rates, the preceding draw can be half a wake tick behind.
      ocean.U.spectrumBlend.value=wavePresentation.blend(now,running);
      ocean.U.windBlend.value=windPresentation.blend(now,running);
      if(world)ocean.U.spectrumDrift.value.lerpVectors(lastDrift,nextDrift,ocean.U.spectrumBlend.value);

      if(waterError)throw waterError;
      if(sub&&(sub.active||!sub.manual)){
        remote.collisionBodies('motorboat',sub.seatedOnLift?null:sub.mesh.position,now,peerCruisers,liftOwner,peerLiftStates);
        if(world?.hasPeerCruisers)world.set('peerCruisers',peerCruisers);
        if(world?.hasPeerLiftStates)world.set('peerLiftStates',peerLiftStates);
        if(!world){
          sub.peerCruisers=peerCruisers;sub.peerLiftStates=peerLiftStates;
          sub.animalTraffic=visitors.contacts();sub.animalJoints=visitors.animalJoints;
        }
      }else if(sub?.peerCruisers||world?.hasPeerCruisers){
        peerCruisers.fill(0);peerLiftStates.fill(0);
        if(world?.hasPeerLiftStates)world.set('peerLiftStates',peerLiftStates);
        if(world?.hasPeerCruisers)world.set('peerCruisers',peerCruisers);
      }
      if(motor&&world?.hasPeerSubs){
        remote.collisionBodies('sub',motor.group.position,now,peerSubs);
        world.set('peerSubs',peerSubs);
      }
      if(world){
        if(poweredBoatTask){
          const atHelm=!animalId&&!microduck&&(motor||!drone?.active&&!sub?.active);
          const helm=atHelm?pilotSticks(axis).yaw:0;
          const policy=atHelm&&!document.hidden&&targetSelect.value===poweredBoatTask.id&&
            Number.isFinite(world.get(tender?'boat.yawRate':'yawRate'))&&
            poweredBoatTask.outputs.every(name=>world.get(name)!==undefined)?getAppliedPolicy(poweredBoatTask.id):null;
          poweredBoatUsesPolicy=poweredBoatPolicy(world,{speed:shaftCommand*(shaftCommand>=0?5:2),turn:.25*helm},policy);
          if(!poweredBoatUsesPolicy){
            world.set('helmLever',helm);world.set('throttleLever',shaftCommand);
          }
        }
        if(world.hasSeaClock){
          const phase=remote.seaTime(world.time,now);
          world.set('seaClockOffset',phase-world.time);
          if(world.hasWindAnchor)world.set('windAnchor',remote.windAnchor(phase,now,
            windField.get('gustEast'),windField.get('gustNorth'),windField.get('travelE'),windField.get('travelN')));
        }
        if(world.hasPeerWake){
          const shareWake=remote.wantsWakeSource && (Boolean(poweredHull) || hasBoat && $('controlTarget').value==='boat');
          world.setWakeSourceRequested(shareWake||hasHullWake||Boolean(physicsEnabled&&model));
          const strips=world.get('waves.sourceStrips');
          const sources=remote.wakeSources(now,shareWake?strips:null,waterStamp());
          world.set('peerWake',visitors.wakes(sources));
        }
        if(drone?.hasRotorWake)drone.wakeSources(remote.rotorWakes(drone.position,now,npcTraffic?.droneWakes));
        if(drone?.hasDroneContact)drone.contactTraffic(remote.droneContacts(drone.position,now,npcTraffic?.droneContactRows));
        supplyDroneDecks(now);
        if(mode==='habitat'&&animalId){
          const frame=visitors.frame(animalId);
          if(frame){
            const offset=flyingGull()?0:animalKind()==='whale'?17:['manta','diver'].includes(animalKind())?1:9;
            world.set('animalPosition',frame.slice(offset,offset+3));
          }
        }
        if(world.hasSwimmerWater&&(model||motor))world.set('swimmerWater',localSwimmerWater());
        if(world.hasAnimalTraffic){
          world.set('animalTraffic',visitors.contacts());
          if(world.hasAnimalJoints)world.set('animalJoints',visitors.animalJoints);
        }
        else if(world.hasAnimals){
          const rows=visitors.contacts();
          world.set('animals',[...rows.subarray(0,6),...rows.subarray(9,15)]);
        }
        advanceWorld(performance.now());
        const waterStarted=probe?performance.now():0;
        const tick=Math.round(world.time*100),waveTick=waterStamp(),fieldTick=Math.floor(tick/25);
        const hullHeight=world.get('waves.height');
        if(hullHeight && hullHeight!==lastHullHeight){
          lastDrift.copy(ocean.U.spectrumDrift.value);
          nextDrift.set(world.get('waves.driftE'),world.get('waves.driftN'));
          if(!lastHullHeight || lastDrift.distanceToSquared(nextDrift)>16)lastDrift.copy(nextDrift);
          ocean.updateHullSpectrum(hullHeight,nextDrift.x,nextDrift.y,world.get('waves.period'),
            hasHullWake?world.get('bowHeight'):undefined,world.get('bowFoam'));
          if(hasHullWake){
            const speed=world.get('bowSpeed')?.[0]??world.get('engine')?.[1]??model?.get('surge');
            ocean.updateHullFoam(world.get('waves.sourceStrips'),waveTick,speed,cat,Boolean(world.get('sternFoamTrail')),
              world.get('bowSpray'),world.get('bowFrame'),world.get('sternFoamTrail'));
          }
          wavePresentation.sample(waveTick,now);
        }
        lastHullHeight=hullHeight;
        if(lastFieldTick!==fieldTick){
          ocean.updateWind(windField.get('field'));
          windPresentation.sample(fieldTick,now);
          ocean.U.cloudTravel.value.set(windField.get(world.hasWindAnchor?'gustEast':'travelE'),windField.get(world.hasWindAnchor?'gustNorth':'travelN'));
          ocean.U.lightning.value.set(windField.get('strikeBearing'),windField.get('strikeFlash'));
          const thunder=windField.get('thunderArrival');if(stormWeather()&&lastThunder!==undefined&&thunder>lastThunder)audio.thunder();
          lastThunder=thunder;lastFieldTick=fieldTick;
        }
        const surfaceTick=Math.floor(tick/20);
        if(surfaceTick!==lastSurfaceTick){
          const surface={tile:world.get('boatWater.tile'),tide:world.get('boatWater.tide'),wind:world.get('boatWater.wind')};
          ocean.update(previousSurface??surface,surface);seaPresentation.sample(surfaceTick,now);
          previousSurface=surface;lastSurfaceTick=surfaceTick;
        }
        ocean.U.blend.value=seaPresentation.blend(now,running);
        wakeTicks=tick;
        if(probe)waveFieldMs=performance.now()-waterStarted;
      }
      if(!world){inlinePhysicsMs=advanceSplit(now,playbackRate>1?18:8);scheduleSplit();}
      ocean.U.spectrumBlend.value=wavePresentation.blend(now,running);
      if(world)ocean.U.spectrumDrift.value.lerpVectors(lastDrift,nextDrift,ocean.U.spectrumBlend.value);
      ocean.U.windBlend.value=windPresentation.blend(now,running);
      const t=world?.time??model.time;
      const cameraOrbit=selectCamera();
      const vehicleOrbit=cameraOrbit.mount.planetZoom&&cameraOrbit.orbit.distance>=planetRange.min;
      const vehicleId=vehicleOrbit?cameraOrbit.id:undefined;
      if(orbitVehicle!==vehicleId){
        resetPlanetOrbit();
        orbitVehicle=vehicleId;
      }
      const planetSelected=vehicleOrbit||cameraMenu.value==='planet';
      if(planetSelected){
        planetViewport.prepare();
        advancePlanetFlight(now);
        const minimum=planetNavigationControls.minDistance;
        if(!vehicleOrbit)cameraOrbit.mount.minDistance=minimum;
        const target=Math.max(minimum,cameraOrbit.orbit.distance);
        cameraOrbit.orbit.distance=target;
        const offset=planetZoom===undefined?0:Math.log(planetZoom/target);
        planetZoom=Math.abs(offset)<.001?target:target*Math.exp(offset*Math.exp(-frameSeconds/.10));
      }else{
        planetZoom=undefined;
        if(planetFlight)cancelPlanetFlight();
      }
      const globeBlend=planetSelected&&planetViewport.ready?planetBlend(planetZoom):0;
      const drawOcean=!trainer.dialog.open&&globeBlend<1;
      probe?.mark('simulation and inputs');
      stepStationAircraft(t);
      if(drone?.active)drone.updateTelemetry(t);
      const s=model?currentBoatPose(t):undefined,subFrame=sub?.frame;
      const wind=model?[model.get('windEast'),model.get('windNorth')]:[windField.get('localEast'),windField.get('localNorth')];
      const focus=s??world.get('focus');
      let extra,mastRotation;
      if(s){
        const [ballastX,ballastY,k,direction,amplitude,phase,mainCar,jibCar,ve,vn,yawRate,sag,vang]=model.getMany(
          ['ballastX','ballastY','swellK','swellBearing','swellAmplitude','swellPhase','mainCar','jibCar','ve','vn','yawRate','exposedSheetSag',cat?'downhaulTension':'vangTension']);
        const ballastZ=cat&&model.has('ballastZ')?model.get('ballastZ'):.52;
        const rightingSide=cat&&model.has('rightingSide')?model.get('rightingSide'):0;
        const ballast=cat?[ballastX,ballastY,ballastZ,rightingSide]:null;
        ocean.U.swellCenter.value.set(s[0],s[1]);
        ocean.U.swell.value.set(amplitude,phase,k*Math.cos(direction),k*Math.sin(direction));
        if(cat){
          $('weightPos').value='Actual ballast · '+positionText(Math.round(100*ballastX),'forward','aft')+' · '+
            positionText(Math.round(100*ballastY),'port','starboard')+(rightingSide?' · Righting':'');
          if(!$('setup').hidden){
            if(hasTraveler&&$('hobieTrim').open){
              const tension=Math.round(model.get('travelerTension'));
              const position=positionText(Math.round(mainCar*100),'port','starboard');
              const label=(tension?tension+' N':'Slack')+' · '+position;
              if($('travelerLoad').textContent!==label)$('travelerLoad').textContent=label;
            }
            if(hasJibTackle&&$('hobieTrim').open){
              const [port,starboard]=model.get('jibSheetLoads').map(Math.round);
              const label='Port '+port+' N · Starboard '+starboard+' N';
              if($('jibSheetLoad').textContent!==label)$('jibSheetLoad').textContent=label;
            }
            $('clewTravel').textContent=(100*model.get('mainClewOffset')).toFixed(1)+' cm';
            if(!halyardControl.hidden){
              const [rake,jibLoad,forestay]=model.getMany(['mastRake','jibHalyardTension','forestayTension']);
              $('jibHalyardLoad').textContent=`${Math.round(jibLoad)} N · ${(rake*180/Math.PI).toFixed(1)}° rake · Forestay ${forestay<5?'slack':Math.round(forestay)+' N'}`;
            }
            if(model.has('mainBlockClearance')){
              const clearance=model.get('mainBlockClearance');
              const bend=model.has('mastBend')?' · Mast bow '+(100*model.get('mastBend')).toFixed(1)+' cm':'';
              $('mainSheetStatus').textContent=`Mainsheet ${Math.round(model.get('mainTension'))} N · ${clearance<.002?'Block to block':(100*clearance).toFixed(1)+' cm between blocks'}${bend}`;
            }
          }
        }
        mastRotation=hasMastRotation?model.get('mastRotation'):undefined;
        extra=[cat?ballastX:0,cat?ballastY:0,mainCar,jibCar,ve,vn,yawRate,0];
        if(t!==meshTime||cat&&drawOcean!==ribbonsInView){
          const geometry={mastRotation,travelerSag:hasTraveler?model.get('travelerSag'):0,
            jibSheetPins:hasJibTackle?model.get('jibSheetPins'):null,rig:hasRigGeometry?model.getMany(sailingRigFields):null,
            sheetPath:hasSheetPath?model.get('sheetPath'):null,
            forestay:cat&&model.has('forestayPath')?model.get('forestayPath'):null,
            cloth:hasClothPanels?model.getMany(sailFields.vertices):null};
          sailShape=geometry.rig&&geometry.cloth?geometry:undefined;
          boat.update(s,ballast,cat?[mainCar,jibCar]:null,sag,cat?model.get('shroudTail'):null,
            cat&&drawOcean?model.get('sailTail'):null,cat?model.get('stayPath'):null,t,geometry);
          ribbonsInView=drawOcean;
        }
        $('vangLoad').textContent=vang.toFixed(0)+' N';
        if(!drone?.active&&!sub?.active)$('readout').textContent='Speed '+(Math.hypot(ve,vn)*knotsPerMetrePerSecond).toFixed(1)+' kn';
      }else{
        ocean.U.swellCenter.value.set(0,0);
        ocean.U.swell.value.fromArray(world.get('swell'));
      }
      if(now>=nextReport){
        updateSeaReport(world?previousSurface?.tile:lastWaveFrame?.incident,ocean.U.swell.value);
        nextReport=now+500;
      }
      const roomTime=remote.seaTime(t,now,!running);
      // WaterColumn's reference harbor tide has a 44714 s period and 1.2 rad current phase.
      currentEnvironment=subFrame?.currentEnvironment??[ocean.U.tide.value,ocean.U.wind.value,ocean.U.bearing.value,
        .12*Math.sin(2*Math.PI*roomTime/44714+1.2)];
      if(now-lastDial>=100&&(!$('dial').hidden||!covarianceOutput.hidden)){
        lastDial=now;
        if(!$('dial').hidden){
          $('dial').classList.toggle('sailing-wind',targetSelect.value==='boat');
          if(courseDial){
            const sailing=targetSelect.value==='boat'&&!animalId&&s&&!motor&&!drone?.active&&!sub?.active;
            const diver=animalId&&animalKind()==='diver';
            let flow=sub?.active?subFrame?.flow:undefined;
            if(diver){
              const frame=visitors.frame(animalId);
              if(frame)flow=sampleActorCurrents([frame.slice(1,4)])?.[0];
            }
            const reading=compassReading(compass,{heading:courseDial.heading,
              trueWind:sailing?(model.has('sailWind')?model.get('sailWind'):wind):courseDial.droneNav?.wind??(diver||sub?.active?wind:undefined),
              cupSpeed:sailing?model.get('cupSpeed'):undefined,vane:sailing?s[30]:undefined,
              noGo:sailing?noGo:undefined,flow});
            drawRaceDial($('dial'),{...courseDial,target:courseTarget,reading,
              pointer:sailing?compassWind.value:'true',noGo:sailing?noGo:undefined,
              detailed:sailing&&compassDetails.checked,drone:Boolean(courseDial.droneNav)});
            // On a small screen the closed header keeps a compass in view, in the button that opens it.
            const mini=$('hudMiniCompass');
            mini.hidden=false;
            if(hud.compact&&$('hudReadouts').hidden)drawMiniCompass(mini,{heading:courseDial.heading,reading,noGo:sailing?noGo:undefined,target:courseTarget});
          }else{
            $('hudMiniCompass').hidden=true;
            const dial=$('dial');dial.getContext('2d').clearRect(0,0,dial.width,dial.height);
            dial.setAttribute('aria-label','Waiting for racer position');
          }
        }
        if(!covarianceOutput.hidden){
          const {position,velocity,wind}=drone.covariance();
          const triplet=values=>values.map(v=>v.toFixed(3)).join(' / ');
          covarianceOutput.textContent='1σ East / North / Up\nPosition '+triplet(position)+' m\nVelocity '+triplet(velocity)+' m/s\nWind E/N '+wind.toFixed(2)+' m/s per axis';
        }
      }

      const vessels=remote.npc.habitat.vessels;
      if(vessels.length!==(npcRows?.length??0)||vessels.some((v,i)=>v.kind!==npcRows[i].kind||v.started!==npcRows[i].started))
        syncNpcVessels(vessels);
      if(npcTraffic){
        if(running||npcRaceUtc===undefined){
          npcRaceUtc=race.get('utc');
          // The itinerary is continuous in UTC, even when Modelica snapshots
          // arrive in batches. Keep scoring on the committed snapshot.
          npcDisplayUtc=Date.now()/1000;
        }
        const nearby=remote.vessels(now).filter(v=>v.hull);
        if(model){
          const [x,y,z,yaw,heel,pitch,ve,vn,yawRate]=model.getMany(['east','north','heave','heading','heel','pitch','ve','vn','yawRate']);
          nearby.push({id:'local',x,y,z,yaw,heel,pitch,ve,vn,yawRate,hull:cat?1:2,rig:readLocalSailRig(),rank:remote.collisionRank()});
        }else if(motor){
          const [x,y,z,heel,pitch,yaw]=world.get('boatPose'),speed=world.get('engine')[1];
          nearby.push({id:'local',x,y,z,yaw,heel,pitch,ve:speed*Math.cos(yaw),vn:speed*Math.sin(yaw),hull:3});
        }
        const npcDrawStarted=probe?performance.now():0;
        const flightScene=vessels.some(row=>row.kind==='drone')||npcTraffic.droneStates().length||[...localDucks.values()].some(d=>d.hasTaxiFrame)?
          flightInputs(nearby,now):undefined;
        npcTraffic.draw(vessels,roomTime,npcRaceUtc,npcDisplayUtc,nearby,drone?.hasVesselDecks,drawOcean,camera.position,flightScene);
        if(probe&&vessels.length){
          const endMs=performance.now();
          npcDrawMs=endMs-npcDrawStarted;
          performanceTimeline.npc({type:'npc-draw',endMs,sceneMs:npcDrawMs,vessels:vessels.length});
        }
        if(world&&(model||motor)){
          world.set('npcVessels',npcTraffic.contacts);
          world.set('npcTilt',npcTraffic.tilts);
        }else if(model){
          const [z,roll,pitch]=race.get('launchPose');
          const traffic=new Float64Array(54),tilt=new Float64Array(12);
          traffic.set(npcTraffic.contacts);tilt.set(npcTraffic.tilts);
          const deck=race.get('deckState');
          traffic.set([1,deck[0],deck[1],deck[3],deck[6],deck[7],deck[11],z,3],45);
          tilt.set([roll,-pitch],10);
          model.set('sceneTraffic',traffic);model.set('sceneTilt',tilt);
        }
        if(hasSailRigInput('scene'))npcTraffic.contactRigs.write(world??model,'scene');
      }
      let whalerState,motorState;
      if(poweredHull){
        if(motor)checkCruiserPower(world,motor);
        const pose=world.get('boatPose'),engineState=readPoweredState();
        const {engine,rpm,speed,steering,starterRemaining,engineRunning,propellerWetFraction}=engineState;
        const rendered=tender&&worldRenderPose(world);
        if(rendered){
          const [w,x,y,z]=rendered.q;
          poweredHull.group.position.fromArray(rendered.r);
          poweredHull.group.quaternion.set(x,y,z,w);
        }else{
          poweredHull.group.position.fromArray(pose);
          poweredHull.group.rotation.set(pose[3],pose[4],pose[5],'ZYX');
        }
        Object.assign(poweredHull,{starterRemaining,engineRunning,propellerWetFraction,maxRPM:world.get('shaftRpmAhead')??poweredHull.maxRPM??1750});
        if(tender){
          tender.draw(engine,frameSeconds,shaftCommand,anchorLowered,bilgeOn);
          whalerState=engineState;
        }else{
          $('yawDegrees').value=$('lampYaw').value+'°';$('tiltDegrees').value=$('lampTilt').value+'°';
          motorState=cruiserNetworkState(engineState);
          const drives=world.get('driveState');
          motor.update(t,rpm,steering,motorState.slice(2,6),roomTime,drives);
          if(drives&&$('motorPanel').open){
            const status=drives[6]>0?'Pivot · ':'';
            const support=world.get('dynamicSupport');
            const running=Number.isFinite(support)?
              ' · '+Math.round(100*support)+'% dynamic lift · '+(-pose[4]*180/Math.PI).toFixed(1)+'° bow trim':'';
            const values=status+'P/S '+Math.round(drives[0])+' / '+Math.round(drives[1])+' shaft rpm · '+
              drives[4].toFixed(1)+'° / '+drives[5].toFixed(1)+'° tabs'+running;
            if($('driveReadout').value!==values)$('driveReadout').value=values;
          }
          motor.setWiper(world.get('wiperAngle')??0);
          motor.setHelmSwitch('search',Boolean(motorState[2]));
          motor.setHelmSwitch('underwater',Boolean(motorState[3]));
          motor.setHelmSwitch('wipers',world.hasWiper&&wiperSwitch.checked);
          motor.setHelmSwitch('anchor',anchorLowered);
          motor.setHelmSwitch('bilge',bilgeOn);
          if(drives?.[6]>0)motor.setHelmControls(drives[0]/2900,steering,drives[1]/2900);
          else motor.setHelmControls(shaftCommand,steering);
          if(imagingActive())imagingPing(now,pose,ocean.sampleSurface,visitors.fish,visitors.contacts);
        }
        drawDriveAnchor(poweredHull);
        const fuel=world.get('fuelState'),bilge=world.get('bilgeState');
        fuelReadout.hidden=!fuel||Boolean(animalId);
        bilgeReadout.hidden=bilgeSwitch.hidden||!bilge;
        if(fuel)fuelReadout.textContent='Fuel '+fuel[0].toFixed(1)+' / '+fuel[1]+' L · '+fuel[2].toFixed(1)+' L/h';
        if(bilge){
          const flood=motor&&world.hasEncounter?world.get('flooding'):null;
          const forward=flood?1000*(flood[10]+flood[25]):0;
          const retained=(motor?'Water aboard ':'Bilge ')+Math.max(0,bilge[0]).toFixed(1)+' L';
          const cabin=forward>.05?' · Forward cabin & bilge '+forward.toFixed(1)+' L':'';
          const pumping=bilgeOn?' · Pump '+bilge[2].toFixed(2)+' L/s':'';
          bilgeReadout.textContent=retained+cabin+pumping;
        }
        if(!animalId)$('readout').textContent=starterRemaining>1e-6?'Starting engine…':Math.round(rpm)+' rpm · '+(knotsPerMetrePerSecond*speed).toFixed(1)+' kn';
      }
      // The draw mesh eases between plant samples. Publish the measured pose
      // so another player's contact solver sees the current hull location.
      let subPose=sub?.mesh;
      if(sub?.active&&sub.frame&&!sub.seatedOnLift&&!sub.releasePending){
        const q=sub.frame.q;
        networkSubPose.position.fromArray(sub.frame.position);
        networkSubPose.quaternion.set(q[1],q[2],q[3],q[0]);
        subPose=networkSubPose;
      }
      world?.setRigContactRequested(cat&&(remote.hasPeers||collisionToggle.checked||
        remote.npc.habitat.vessels.some(row=>row.kind==='hobie')));
      let playerPosition=microduck?.subject.position;
      if(animalId&&remote.hasPeers){
        const frame=visitors.frame(animalId),kind=animalKind();
        const offset=kind==='gull'?0:kind==='whale'?17:['manta','diver'].includes(kind)?1:9;
        if(frame?.length>=offset+3)playerPosition=networkPlayerAnchor.set(frame[offset],frame[offset+1],frame[offset+2]+1);
      }
      if(microduck&&remote.hasPeers){
        playerPosition=networkPlayerAnchor.copy(microduck.subject.position);playerPosition.z+=.15;
      }
      const poseKind=networkPoseKind();
      const networkStarted=probe?performance.now():0;
      remote.frame(now,s,cat,extra,subPose,drone?.group,poseKind,lamp?.visible,drone,motor?.group,motorState,roomTime,mastRotation,sub?.frame?.rpm,
        sub?.active&&!sub.seatedOnLift?sub.frame?.time??NaN:t,tender?.group,whalerState,
        {localRig:readLocalSailRig,sailView,cameraPosition:camera.position,playerPosition,localPresentation:microduck?.presentation,workerPose:workerPublishesPose(poseKind)});
      if(probe)networkFrameMs=performance.now()-networkStarted;
      if(!starting)updateEncounter(now,t,roomTime,running);
      reportFleet(now);
      updateSailAeroStatus();
      if(motor)motorDisplay.apply(motor.group,t,now,running);
      remote.seatRemoteRiders(motor?.group);
      const litBoats=[...remote.cruisers],lighting=ocean.U;
      if(backgroundCruiser?.group.visible)litBoats.push(backgroundCruiser);
      if(remoteEncounterCruiser?.group.visible)litBoats.push(remoteEncounterCruiser);
      let litCount=0;
      for(let i=motor?-1:0;i<litBoats.length&&litCount<5;i++){
        const cruiser=i<0?motor:litBoats[i],lamp=cruiser.searchlight,downlights=cruiser.underwaterLamps[0].intensity>0;
        const base=4*litCount++,p=cruiser.group.position;
        if(base===0)lighting.searchlightPivot.value.copy(lamp.swivel.position);
        lighting.cruiserPose.value.set([p.x,p.y,p.z,cruiser.group.rotation.z],base);
        lighting.cruiserTilt.value.set([cruiser.group.rotation.x,cruiser.group.rotation.y],base/2);
        lighting.cruiserAim.value.set([lamp.swivel.rotation.z,lamp.swivel.rotation.y,Number(lamp.light.intensity>0),Number(downlights)],base);
      }
      lighting.cruiserCount.value=litCount;
      document.body.dataset.visiblePeers=remote.visible;
      // Advance optical phase every display frame. Synchronize gently to the
      // physics clock so a late worker packet cannot snap all the ripples.
      const swell=ocean.U.swell.value,origin=ocean.U.swellCenter.value;
      const phase=swell.y-origin.x*swell.z-origin.y*swell.w;
      const localPos=drone?.active?drone.position:sub?.active?(sub.frame?.position??focus):focus;
      if(rosterRevision!==remote.npc.revision){
        rosterRevision=remote.npc.revision;
        if(!world&&remote.npc.animals.size){
          contactLoad??=loadInstance('HullWildlife',{hullClass:cat?1:2}).then(model=>{contactModel=model;}).catch(console.error);
        }
        const cameraSelect=$('cameraDepth');
        for(const kind of ['whale','shark','manta','diver']){
          const option=cameraSelect.querySelector('[value="'+kind+'"]');
          const hide=!remote.npc.animals.has(kind)&&animalId!==kind&&animalKind()!==kind;
          if(option.hidden!==hide)option.hidden=hide;
          if(option.disabled!==hide)option.disabled=hide;
          if(option.selected&&option.disabled)cameraSelect.value='deck';
        }
        const firstPerson=cameraSelect.querySelector('[value="diverEyes"]');
        const hideEyes=cameraSelect.querySelector('[value="diver"]').hidden;
        firstPerson.hidden=firstPerson.disabled=hideEyes;
        if(hideEyes&&firstPerson.selected)cameraSelect.value='deck';
        const gulls=remote.npc.habitat.gulls;
        targetSelect.querySelector('[value="gull"]').disabled=Boolean(remote.npc.seat('gull')&&remote.npc.seat('gull')!==remote.npc.self);
        for(const option of [...targetSelect.options]){
          if(option.dataset.spawn&&!remote.npc.animals.has(option.value))option.remove();
          if(option.dataset.gull&&gullIndex(option.value)>=gulls.length)option.remove();
        }
        for(let i=1;i<gulls.length;i++){
          const id='gull-'+(i+1);
          let option=targetSelect.querySelector('[value="'+id+'"]');
          if(!option){option=new Option('Herring gull '+(i+1),id);option.dataset.gull='1';targetSelect.add(option);}
          option.disabled=Boolean(remote.npc.seat(id)&&remote.npc.seat(id)!==remote.npc.self);
        }
        for(const a of remote.npc.animals.values()){
          let option=[...targetSelect.options].find(o=>o.value===a.id);
          if(!option){option=new Option(animalLabel(a),a.id);option.dataset.spawn='1';targetSelect.add(option);}
          option.disabled=!!a.seat&&a.seat!==remote.npc.self;
        }
        const ownGull=flyingGull()&&remote.npc.occupiedGull();
        if(ownGull&&gullIndex(ownGull)!==gullIndex(animalId)){
          animalId=ownGull;targetSelect.value=ownGull;lastInput=-Infinity;
        }
        if(animalId)touchControls();
      }
      syncGullViews();
      restoreCamera();
      refreshTakeover();
      updateSpawnAvailability();
      refreshRepositories();
      let diverBrief='';
      if(animalId){
        const a=remote.npc.animals.get(animalId),own=ownsAnimal();
        const seat=remote.npc.seat(animalId);
        if(startLearned&&own&&animalId==='diver'){
          startLearned=false;remote.npc.diverMode(animalId,false,true,getAppliedPolicy('diver')?.weights);
        }
        if(!seat&&now-lastClaim>=900){remote.npc.select(animalId,animalId==='diver'?saved?.diverSpawn??initial.diverSpawn:undefined);lastClaim=now;}
        if(own&&!a?.auto&&now-lastInput>=(flyingGull()?(remote.npc.host?30:60):100)){
          const sprintSwimmer=['manta','diver','shark'].includes(animalKind());
          const swimAxis=sprintSwimmer?(a,b)=>axis(a,b,fineControl() ? .25 : 1):axis;
          const stick=animalSticks(swimAxis,animalKind());
          const diver=animalKind()==='diver';
          const fast=sprintSwimmer&&(fastControl()||touchFastSwim)&&!fineControl();
          const vest=diver?axis('VestInflate','VestVent',1):0;
          const strafe=diver&&a?.learned?swimAxis('StrafeLeft','StrafeRight'):0;
          const sharkWeights=animalKind()==='shark'?getAppliedPolicy('shark')?.weights:undefined;
          const shark=animalKind()==='shark'?{mode:sharkWeights?'saved':sharkPreset,weights:sharkWeights?.flat()}:undefined;
          remote.npc.steer(animalId,[stick.yaw,stick.pitch,stick.throttle],stick.roll,fast,vest,strafe,
            diver&&Boolean(torchDemand.get(animalId)),shark);
          lastInput=now;
        }
        const state=visitors.frame(animalId);
        if(flyingGull()){
          const afloat=(state?.[22]??Number(state?.[19]>.45))>0;
          const status=own?(afloat?'Swimming':'Manual flight'):seat?'Piloted by another player':'Waiting for gull';
          const motion=state&&(afloat?Math.abs(state[21]).toFixed(1)+' m/s through water':
            (state[2]-ocean.U.tide.value).toFixed(1)+' m altitude · '+(state[20]??state[4]).toFixed(1)+' m/s airspeed');
          $('readout').textContent=motion?status+' · '+motion:status;
          const gullKeys=$('gullKeys');
          const hint=afloat?(mobile?'Left stick forward to paddle · Left forward + right back to take off':wasd()?
            'W paddle · A/D turn · Hold W + R to take off · C call':'W paddle · A/D turn · Hold W + ↓ to take off · C call'):
            wasd()?'R pull up · F push down · Q/E bank · A/D turn · W flap · S glide · C call':
              '↓ pull up · ↑ push down · ←/→ bank · A/D turn · W flap · S glide · C call';
          if(gullKeys.textContent!==hint)gullKeys.textContent=hint;
          const left=$('sticks').firstElementChild;
          if(left){
            const label=afloat?'Turn / paddle':'Turn / flap';
            if(left.lastElementChild.textContent!==label){
              left.lastElementChild.textContent=label;left.setAttribute('aria-label',label);
            }
          }
        }
        const breaching=own&&a?.breachAt!=null;
        $('animalBreach').disabled=!own||breaching;
        if(a?.kind==='diver'&&state){
          const depth=state[divePacket.computer]??Math.max(0,ocean.sampleSurface(state[1],state[2])-state[3]);
          diverBrief=state[21]>.90?(depth>.05?'Wading':'Walking')+' · '+depth.toFixed(1)+' m deep':depth.toFixed(1)+' m deep';
          if(a.auto)diverBrief='Auto patrol · '+diverBrief;
          let details='';
          if(a.learned)diverBrief+=' · Learned swim';
          if(state.length>=divePacket.posture){
            const [bar,ambient,ceiling,gradient]=state.slice(divePacket.gauge);
            const ascent=state[divePacket.start+17],exposure=state[divePacket.start+18];
            const minutes=Math.max(0,state[divePacket.start+19]-(state[divePacket.log+4]??0))/60;
            const warnings=[];
            if(bar<=.02&&depth>.55)warnings.push('Out of air');
            else if(bar<=50)warnings.push('Low air');
            if(exposure>=6)warnings.push('Elevated bends risk');
            if(ceiling>depth+.15)warnings.push('Above deco ceiling');
            if(ascent>9)warnings.push('Rapid ascent');
            diverBrief+=' · '+Math.round(bar)+' bar air · '+(ascent>=0?'↑':'↓')+Math.abs(ascent).toFixed(1)+' m/min';
            if(state.length>=divePacket.axial)diverBrief+=' · BCD '+state[divePacket.vest+1].toFixed(1)+' L';
            const meter=state.length>=divePacket.joints;
            if(meter){
              const ndl=state[divePacket.computer+1];
              diverBrief+=ceiling>.1?' · Deco':(' · NDL '+(ndl>=99?'99+':ndl<1?'<1':Math.floor(ndl))+' min');
              const stop=Math.max(0,180-state[divePacket.log+2]);
              if(state[divePacket.log+3]>.5&&stop>0&&depth<7&&ceiling<=.1)diverBrief+=' · Safety stop '+Math.ceil(stop)+' s';
            }
            if(ceiling>.1)diverBrief+=' · Ceiling '+ceiling.toFixed(1)+' m';
            if(warnings.length)diverBrief+=' · '+warnings.join(' · ');
            details=' · Dive '+Math.floor(minutes)+':'+String(Math.floor(minutes*60)%60).padStart(2,'0')+
              ' · Ambient '+ambient.toFixed(2)+' bar · Fast tissue N₂ '+state[divePacket.start+1].toFixed(2)+' bar · N₂ gradient '+Math.round(gradient*100)+'%';
            if(meter)details+=' · Max '+state[divePacket.log].toFixed(1)+' m · '+Math.floor(state[divePacket.computer+2])+' min to 50 bar at current effort';
          }
          $('readout').textContent=diverBrief+details;
        }else if(a?.kind==='manta'&&state){
          const elapsed=state[16],airborne=state[21]>.5;
          const status=airborne?'Airborne':elapsed<10?'Breach':state[19]>.5?'Gliding':'Swimming';
          $('animalBreach').disabled=!own||elapsed<10;
          $('readout').textContent=status+' · '+Math.abs(state[3]-ocean.sampleSurface(state[1],state[2])).toFixed(1)+
            (airborne?' m above water':' m deep')+' · '+Math.hypot(state[4],state[5],state[6]).toFixed(1)+' m/s';
        }else if(a&&state){
          const w=a.kind==='whale';
          const feedKey=wasd()?' (X)':' (F or X)';
          $('animalFeed').textContent=(w?'Engulf fish':'Bite')+feedKey;
          $('animalFeed').disabled=!own||(a.feedAt!=null&&state[0]-a.feedAt<(w?3.2:1.2));
          $('fishCaught').textContent=(a.caught??0)+' fish caught';
          if(now-lastFishPing>=200){
            fishDisplay(visitors.ping(a),remote.npc.habitat.restock,remote.npc.latest?.frame[0]??0);
            lastFishPing=now;
          }
          let status=own?(w?'Manual swim':(fastControl()||touchFastSwim)&&!fineControl()?'Sprint swim':'Learned swim'):a.seat?'Piloted by another player':'Autopilot';
          if(breaching){
            const elapsed=state[0]-a.breachAt;
            status=elapsed<(w?15.8:5)?(w?'Breach · Building speed':'Breach · Target 15 m/s'):elapsed<(w?22:7)?'Breach · Climbing':'Breach · Recovering';
          }
          $('readout').textContent=status+' · '+Math.max(0,state[23]-state[w?19:11]).toFixed(1)+' m deep · '+Math.hypot(state[w?27:65]??0,state[w?28:66]??0).toFixed(1)+' m/s';
        }
      }
      let localHull;
      if(s)localHull={id:'local-hull',local:true,kind:'boat',hull:cat?1:2,x:s[0],y:s[1],z:s[3],yaw:s[2],heel:s[4],pitch:s[5],ve:extra[4],vn:extra[5],yawRate:extra[6]};
      else if(motor){
        const [x,y,z,heel,pitch,yaw]=world.get('boatPose'),speed=world.get('engine')[1];
        if(lastCruiserHull?.time!==t){
          const dt=t-(lastCruiserHull?.time??t),sampled=dt>.001&&dt<.5;
          const angle=yaw-(lastCruiserHull?.yaw??yaw);
          const yawRate=sampled?Math.atan2(Math.sin(angle),Math.cos(angle))/dt:0;
          const deck=world.get('landingDeck');
          lastCruiserHull={id:'local-hull',local:true,kind:'motorboat',hull:3,time:t,x,y,z,heel,pitch,yaw,
            ve:deck?.[6]??(sampled?(x-lastCruiserHull.x)/dt:speed*Math.cos(yaw)),
            vn:deck?.[7]??(sampled?(y-lastCruiserHull.y)/dt:speed*Math.sin(yaw)),
            vu:deck?.[8]??(sampled?(z-lastCruiserHull.z)/dt:0),yawRate,
            we:deck?.[9]??0,wn:deck?.[10]??0,wu:deck?.[11]??yawRate};
        }
        localHull=lastCruiserHull;
      }
      if(motor&&localHull){
        const measured=world.hasSternLift?world.get('sternLiftState'):undefined;
        remote.lifts.tick(Math.max(0,t-(liftTime??t)),now,localHull,remote.vessels(now),measured?.[0],
          world.hasSternLift?(world.get('sternLiftBottomPose')??world.get('sternLiftPose')):undefined,measured?.[1],world.get('sternLiftPose'),world.get('sternHoistCable'));
        liftTime=t;
        const lift=remote.lifts.local;
        if(world.hasSternLift){
          world.set('sternLiftGoal',lift.goal);
          world.set('sternLiftOccupied',Number(Boolean(lift.rider)));
        }
        motor.setLift(lift.level,lift.cable,localHull,Boolean(lift.rider),lift.pose,lift.goal);moveLift.textContent=lift.goal?'Launch over port side (Space)':'Recover to deck (Space)';
        $('sternLiftStatus').value=(lift.level===0?'Magnet alongside':lift.level===1?'Stowed on deck':lift.level<.38?(lift.goal?'Hoisting':'Paying out'):lift.level<.74?(lift.goal?'Slewing inboard':'Slewing outboard'):(lift.goal?'Lowering to cradle':'Lifting clear of deck'))+
          (lift.rider?' · '+remote.playerName(lift.rider):'');
      }
      if(sub?.active){
        const self=remote.npc.self;
        if(!liftOwner&&self&&!sub.releasePending){
          for(const [id,lift] of remote.lifts.remote)if(lift.rider===self){liftOwner=id;break;}
        }
        if(liftOwner){
          const boat=remote.liftCarrier(liftOwner,now),lift=remote.lifts.remote.get(liftOwner);
          const drop=remote.lifts.takeDrop(liftOwner);
          if(drop){
            unseat(drop);
          }else if(boat&&lift?.rider===self){
            setMount(boat,lift);
          }else if(!lift||lift.rider!==self){
            // Lowering the lift releases at its final height even if we missed its last moving frame.
            if(seated&&boat&&lift)setMount(boat,lift);
            unseat();
          }else if(seated){
            // A delayed pose packet freezes the displayed cruiser. Keep its latch and stop feedforward.
            sub.hoist.fill(0,4,7);sub.hoistAngularVelocity=[0,0,0];
          }
        }
      }
      const sharkPuppeting=animalKind()==='shark'&&ownsAnimal()&&(puppetKeys.size>0||now<sharkMouthUntil||sharkMouth>.002);
      const mouthDt=Math.min(.10,(now-(sharkMouthTime??now))/1000),mouthTarget=Number(sharkPuppeting&&puppetKeys.size>0);
      sharkMouthTime=now;
      sharkMouth+=(mouthTarget-sharkMouth)*-Math.expm1(-mouthDt/(mouthTarget?.024:.037));
      visitors.setMouthOverride(sharkPuppeting?sharkMouth:undefined);
      const wildlifeStart=probe?performance.now():0;
      visitors.update(t,now,wind,ocean.U.tide.value,{id:'local',player:true,local:true,kind:targetSelect.value,
        x:localPos[0],y:localPos[1],z:targetSelect.value==='boat'?localPos[3]:localPos[2],
        ve:targetSelect.value==='boat'?extra[4]:sub?.active?(subFrame?.velocity?.[0]??0):0,
        vn:targetSelect.value==='boat'?extra[5]:sub?.active?(subFrame?.velocity?.[1]??0):0,
        yaw:sub?.active?sub.mesh.rotation.z:drone?.active?drone.group.rotation.z:0,
        pitch:sub?.active?sub.mesh.rotation.y:0,heel:sub?.active?sub.mesh.rotation.x:0},
        model?[model.get('currentEast'),model.get('currentNorth')]:[.2,.04],localHull);
      visitors.surfaceWakes(ocean.swimmerWater,now);
      if(probe&&(remote.npc.animals.size||remote.npc.habitat.gulls.length)){
        const endMs=performance.now();
        wildlifeDrawMs=endMs-wildlifeStart;
        performanceTimeline.npc({type:'wildlife-draw',endMs,wildlifeDrawMs});
      }
      if(mapDialog.open&&now-lastChart>=120){
        lastChart=now;
        const controlled=animalId&&visitors.cameraSubject(animalId)?.position;
        const points=spawnPoints();
        if(!spawnForm.hidden)listSpawns(points);
        localChart.draw(controlled?.x??localPos[0],controlled?.y??localPos[1],points.filter(p=>Number.isFinite(p.x)),spawnForm.hidden?null:spawnSelect.value);
      }
      const opticalRateLimit=speedSelect.disabled?1:playbackRate+.5;
      if(t!==meshTime){
        if(meshTime!==undefined && t>meshTime && now>observedWall){
          const elapsed=(now-observedWall)/1000;
          const gain=1-Math.exp(-elapsed/.35);
          simulationRate+=gain*(Math.min(opticalRateLimit,(t-meshTime)/elapsed)-simulationRate);
          swellRate=(phase-previousSwellPhase)/(t-meshTime);
        }
        observedWall=now;previousSwellPhase=phase;
        life.update(t);meshTime=t;
      }
      if(opticalTime===undefined||starting||!running||Math.abs(t-opticalTime)>.4)opticalTime=t;
      else opticalTime=Math.min(t+.05,opticalTime+frameSeconds*Math.max(0,Math.min(opticalRateLimit,simulationRate+4*(t-opticalTime))));
      seabedTime.value=opticalTime;
      island.userData.updatePalms(opticalTime,ocean.sampleWind);
      ocean.U.tm.value=opticalTime;
      const modes=world?.get('shortWaves');
      if(modes)ocean.updateShortWaves(modes,t);
      swell.y+=Math.max(-.08,Math.min(.08,opticalTime-t))*Math.max(-3,Math.min(3,swellRate));
      const pose=race.has('dockState')?race.get('dockState'):null;
      dock.level=updateLanding(opticalTime,pose,ocean.sampleSurface);
      ocean.U.dockLevel.value=dock.level;
      jetty?.userData.setLevel(dock.level);
      let hullBlend=1;
      if(s){
        if(world)hullBlend=hullDisplay.apply(boat.group,t,now,running);
        ocean.U.boat.value.set(boat.group.position.x,boat.group.position.y,boat.group.rotation.z,s[10]);
        boat.group.localToWorld(orbitCenter.copy(helmSeat));
      }else{
        if(motor||tender){orbitCenter.copy((motor??tender).group.position);orbitCenter.z+=.85;}
        else orbitCenter.fromArray(focus);
        ocean.U.boat.value.set(orbitCenter.x,orbitCenter.y,poweredHull?.group.rotation.z??0,world?.get('bowSpeed')?.[0]??0);
      }
      probe?.mark('scene and camera updates');
      if(profile.spray&&motor&&world){
        // Sample against the hull and water used in this draw.
        const {position,rotation}=motor.group;
        position.toArray(sprayPose);
        sprayPose[3]=rotation.x;sprayPose[4]=rotation.y;sprayPose[5]=rotation.z;
        ocean.samplePlaning(opticalTime,sprayPose,world.get('cruiserContactVertices'),world.get('engine')[1],
          world.get('bowSpray'),waterStamp(),world.get('waves.sourceStrips'),world.get('bowSources'),world.get('dynamicSupport'),world.get('bowProfile'));
      }else if(profile.spray&&cat&&world)ocean.samplePlaning(t,ocean.U.boat.value,world.get('bowSpeed'),world.get('bowSpray'),
        waterStamp(),world.get('waves.sourceStrips'),world.get('bowSources'),world.get('boat.bowProfile'));
      ocean.drawSpray(opticalTime);
      probe?.mark('bow spray');
      const viewMode=$('cameraDepth').value;
      const modelCamera=modelCameraView();
      const cameraEntity=selectCamera();
      const {angle,tilt,distance:requestedDistance}=cameraEntity.orbit;
      const distance=vehicleOrbit?Math.min(requestedDistance,planetRange.initial):requestedDistance;
      const skipperView=viewMode==='ballast'&&boat?.ballastPosition;
      const fov=modelCamera?.fovDegrees??(skipperView?60:viewMode==='motorCabin'?63:viewMode==='motorHelm'?62:(viewMode==='onboard'||Object.hasOwn(cruiserUnderwaterViews,viewMode))?64:52);
      cameras.projection(fov);
      camera.up.set(0,0,1);
      agibotPreview?.draw?.(running?frameSeconds:0);
      if(skipperView){
        const orientation=boat.group.quaternion;
        camera.position.copy(boat.ballastPosition);
        camera.position.z+=.72;
        boat.group.localToWorld(camera.position);
        fpvForward.set(Math.cos(.12),0,-Math.sin(.12));
        camera.lookAt(fpvForward.applyQuaternion(orientation).add(camera.position));
      }else{
        const inspectionOrbit=physicsEnabled&&boat&&!animalId&&!sub?.active&&!drone?.active&&viewMode==='deck';
        if(inspectionOrbit)orbitCenter.z+=cat?2.2:.7;
        const orbitDistance=inspectionOrbit?distance*1.22:distance;
        const horizontal=orbitDistance*Math.cos(tilt);
        camera.position.set(horizontal*Math.cos(angle),horizontal*Math.sin(angle),orbitDistance*Math.sin(tilt)).add(orbitCenter);
        if(viewMode==='line')camera.position.z=ocean.sampleSurface(camera.position.x,camera.position.y,true);
        camera.position.z=Math.max(wildlifeBed(camera.position.x,camera.position.y)+.26,camera.position.z);
        camera.lookAt(orbitCenter);
      }
      const flightHud=$('flightHud');
      const droneFpv=drone?.active && $('cameraDepth').value==='fpv';
      const video=$('fpvVideo');
      if(droneFpv && !video.style.getPropertyValue('--fpv-grain')){
        const grain=document.createElement('canvas');grain.width=grain.height=96;
        const ctx=grain.getContext('2d'),noise=ctx.createImageData(96,96);
        for(let i=0;i<noise.data.length;i+=4){
          noise.data[i]=noise.data[i+1]=noise.data[i+2]=Math.random()*255;
          noise.data[i+3]=255;
        }
        ctx.putImageData(noise,0,0);
        video.style.setProperty('--fpv-grain','url('+grain.toDataURL()+')');
      }
      if(video.hidden===Boolean(droneFpv))video.hidden=!droneFpv;
      updateSubPower();
      const subFpv=sub?.active && $('cameraDepth').value==='onboard' && sub.frame?.estimate;
      flightHud.hidden=!hud.enabled('fpv',true)||Boolean(animalId)||!(droneFpv||(subFpv&&!sub.breached));
      if(!flightHud.hidden&&droneFpv){
        const landingMode=drone.landing&&drone.landingState;
        const mode=drone.disarmed?(automaticCut?'Landed · disarmed':flightControl.value==='takeoff'?'Auto takeoff ready':'Disarmed'):
          drone.takingOff?'Auto takeoff':drone.landing?(['Autoland','Autoland searching','Autoland acquired','Autoland acquired','Autoland landed'][landingMode]??'Autoland'):
          missionPhase==='active'||missionPhase==='complete'?'Ground station mission':!drone.manual?'Race autopilot':drone.learned&&flightControl.value==='0'?
            'Position hold (RL)':flightControl.selectedOptions[0]?.text;
        drawInstruments({...drone.instruments(),...drone.hudTelemetry(),mode},camera.fov,renderer.domElement.clientHeight,courseTarget);
      }
      if(!flightHud.hidden&&subFpv){
        const {estimate:e,vertical,battery}=sub.frame;
        const mode=sub.seatedOnLift?'On lift':!sub.manual?'Autopilot':subMode.selectedOptions[0]?.text;
        drawInstruments({sub:true,roll:e[6],pitch:e[7],yaw:e[3],speed:Math.hypot(e[4],e[5]),level:-e[2],vertical,batteryVoltage:battery?.[1],mode},
          camera.fov,renderer.domElement.clientHeight);
      }
      course.setDeckPose();
      stationAircraft?.draw($('sky').value==='Sunset'||ocean.U.sunDir.value.z<.02,t);
      if(drone){
        drone.draw($('sky').value==='Sunset'||ocean.U.sunDir.value.z<.02,now/1000);
        if(drone.active)updateDroneLightSwitch();
        if(drone.onCarrier){
          inverseDeck.copy(course.committee.quaternion).invert();
          deckLocalDronePosition.copy(drone.group.position).sub(course.committee.position).applyQuaternion(inverseDeck);
          deckLocalDroneRotation.multiplyQuaternions(inverseDeck,drone.group.quaternion);
        }
        if(world)flightDisplay.apply(drone.group,t,now,running);
      }
      if(world)committeeDisplay.apply(course.committee,t,now,running);
      course.updateMotion(ocean.sampleWind);
      ocean.updateWhalers(launchHull,course.committee,tender?.group,remote.engineBoats);
      if(drone){
        if(drone.onCarrier){
          drone.group.position.copy(deckLocalDronePosition).applyQuaternion(course.committee.quaternion).add(course.committee.position);
          drone.group.quaternion.multiplyQuaternions(course.committee.quaternion,deckLocalDroneRotation);
        }
        if(drone.active){
          const {position}=drone.group;
          if($('cameraDepth').value==='fpv'){
            placeDroneCamera(camera);
          }else if($('cameraDepth').value==='droneDown'){
            placeDownCamera(T,camera,drone.group);
          }else{
            const radius=distance*.6,horizontal=radius*Math.cos(tilt);
            const {x,y,z,w}=drone.group.quaternion;
            const azimuth=angle+Math.atan2(2*(w*z+x*y),1-2*(y*y+z*z));
            camera.position.set(horizontal*Math.cos(azimuth),horizontal*Math.sin(azimuth),radius*Math.sin(tilt)).add(position);
            if(Math.abs(horizontal)<.001)camera.up.set(-Math.cos(azimuth),-Math.sin(azimuth),0);
            camera.lookAt(position);
          }
        }
      }
      const showSensorImage=!animalId&&sub?.active&&!sub.breached && $('subSensors').open;
      const showDvl=!animalId&&sub?.active&&!sub.breached&&$('showDvlRays').checked&&$('cameraDepth').value==='deck';
      if(running&&sub){
        sub.update(t,axis,ocean.U.wind.value,ocean.U.bearing.value,showSensorImage,showDvl,ocean.sampleSurface,fastControl()&&!fineControl());
      }
      if(sub)updateSubBallast();
      const aimOutput=$('subAim');
      aimOutput.hidden=!sub?.active||!sub.manual||sub.seatedOnLift||sub.breached||Boolean(world&&!world.hasSubMode);
      if(!aimOutput.hidden){
        const pitchScale=sub.mode===2?.90:sub.pitchLimit;
        const amount=Math.round(Math.abs(sub.pitchCommand)*pitchScale*180/Math.PI);
        const text=(sub.mode===2?'Pitch rate':'Pitch target')+' · '+(amount?amount+(sub.mode===2?'°/s ':'° ')+(sub.pitchCommand<0?'up':'down'):sub.mode===2?'neutral':'level');
        if(aimOutput.value!==text)aimOutput.value=text;
      }
      updateAbyssEncounter(sub,t,subFpv&&!animalId);
      if(seated)applyRiderPose(T,sub.mesh,seated.pose);
      sub?.drawDvl(showDvl,now);
      ocean.U.subPortCount.value=0;
      addSubWaterMask(sub?.mesh,true);
      for(const group of remote.submarines)addSubWaterMask(group,false);
      if(sub?.active){
        const p=sub.mesh.position;
        if($('cameraDepth').value==='onboard'){
          placeSensor(camera);sub.mapGroup.visible=false;
        }else{
          const range=.6*distance*piccardScale;
          camera.position.set(p.x+range*Math.cos(angle),p.y+range*Math.sin(angle),p.z+range*Math.sin(tilt));camera.lookAt(p);
        }

      }
      if(motor&&cruiserViews[$('cameraDepth').value])placeCruiserCamera(camera,$('cameraDepth').value);
      const view=$('cameraDepth').value;
      duckSpray?.draw(performance.now()/1000);
      for(const duck of localDucks.values())duck.draw(now);
      if(!starting)drawSpawnEffects(now);
      if(microduck)$('readout').textContent=microduck.status();
      const towelView=view==='islandTowel'&&Number.isFinite(towelDeckHeight);
      const npcSubject=npcTraffic?.subject(view);
      const subjectId=view==='diverEyes'?(animalKind()==='diver'?animalId:'diver'):
        (!flyingGull()&&animalId&&view===animalKind()?animalId:view);
      const duckSubject=localDucks.get(view)?.subject;
      const parkedSubject=view==='local-drone'?drone?.group:view==='local-sub'?sub?.mesh:undefined;
      const subject=duckSubject??npcSubject??parkedSubject??visitors.cameraSubject(subjectId);
      const closeDuck=isMicroduckSubject(subject);
      const diverEye=view==='diverEyes'&&subject?.getObjectByName('Diver eye');
      maskRim.toggleAttribute('hidden',!diverEye);
      if(view!==followView||npcSubject||diverEye)followedSubject=null;
      followView=view;
      // A missing wildlife snapshot can last a frame during a roster refresh.
      const holdTarget=!subject&&followedSubject&&now-followTime<250;
      if(planetSelected&&!vehicleOrbit){
        const [x,y]=island.userData.chartTerrain.center;
        planetTarget.set(x,y,2);
        planetNavigationControls.applyAnchor(planetViewport.ready?planetZoom:Math.min(planetZoom,650),angle,tilt);
      }else if(Object.hasOwn(islandViews,view)){
        const [x,y]=island.userData.chartTerrain.center;
        const [,cx,cy,cz,tx,ty,tz]=islandViews[view];
        const level=view==='waterline'?ocean.sampleSurface(x+cx,y+cy):beachViews.has(view)?ocean.U.tide.value:0;
        camera.position.set(x+cx,y+cy,level+cz);
        camera.up.set(0,0,1);
        camera.lookAt(x+tx,y+ty,level+tz);
      }else if(towelView){
        camera.position.set(islandWalk.x-.89,islandWalk.y-.47,towelDeckHeight+.50);
        camera.up.set(0,0,1);
        camera.lookAt(islandWalk.x+.09,islandWalk.y+.10,towelDeckHeight+.12);
      }else if(diverEye){
        diverEye.getWorldPosition(camera.position);diverEye.getWorldQuaternion(eyeOrientation);
        camera.up.set(0,0,1).applyQuaternion(eyeOrientation);
        eyeDirection.set(1,0,0);
        camera.lookAt(eyeDirection.applyQuaternion(eyeOrientation).add(camera.position));
      }else if(subject||holdTarget){
        const target=npcSubject?subject.position:holdTarget?followTarget:wildlifeOrbitTarget(subject,now);
        const subjectDistance=npcSubject?npcSubject.userData.orbitDistance*cameraEntity.zoom:distance;
        const range=subjectDistance*Math.cos(tilt);
        camera.position.copy(target);
        camera.position.x+=range*Math.cos(angle);
        camera.position.y+=range*Math.sin(angle);
        camera.position.z=Math.max(wildlifeBed(camera.position.x,camera.position.y)+(closeDuck?.035:.26),target.z+subjectDistance*Math.sin(tilt));
        camera.up.set(0,0,1);
        camera.lookAt(target);
      }
      if(modelCamera)cameras.place(modelCamera);
      const pivot=modelCamera?.anchor.getWorldPosition(orbitCenter)??subject?.position??
        (drone?.active?drone.group.position:sub?.active?sub.mesh.position:orbitCenter);
      const range=Math.max(closeDuck?.29:2,camera.position.distanceTo(pivot));
      if(!planetSelected||vehicleOrbit)cameras.apply(range,frameSeconds,fastControl(),wildlifeBed,closeDuck ? .035 : .20,subject?.userData.guardCamera);
      if(vehicleOrbit){
        planetTarget.copy(pivot);
        vehicleOffset.copy(camera.position).sub(pivot);
        vehicleOrbitBearing??=Math.atan2(vehicleOffset.y,vehicleOffset.x)-angle;
        const blend=T.MathUtils.smoothstep(planetZoom,planetRange.min,planetRange.initial);
        vehicleEye.copy(camera.position);
        vehicleUp.copy(camera.up);
        vehicleAim.copy(camera.quaternion);
        planetNavigationControls.applyAnchor(planetViewport.ready?planetZoom:Math.min(planetZoom,650),angle+vehicleOrbitBearing,Math.max(tilt,.18));
        camera.position.lerp(vehicleEye,1-blend);
        camera.up.lerp(vehicleUp,1-blend).normalize();
        camera.quaternion.slerp(vehicleAim,1-blend);
        camera.updateMatrixWorld();
      }
      if(keepPlanetAnchor&&pointers.size===0&&planetZoom===requestedDistance){
        keepPlanetAnchor=false;
        planetNavigationControls.clear();
      }
      if(view==='waterline'||(view==='line'&&!sub?.active&&!drone?.active)){
        const eye=camera.position;
        const surface=ocean.sampleSurface(eye.x,eye.y,true);
        const floor=wildlifeBed(eye.x,eye.y)+.20;
        eye.z=Math.max(Math.min(eye.z,floor),waterlineCameraHeight(eye.z,surface));
      }
      if(closeDuck&&subject.position.z>=microduckWalk.deckHeight&&microduckWalk.contains(camera.position.x,camera.position.y))
        camera.position.z=Math.max(camera.position.z,microduckWalk.deckHeight+.025);
      islandDress?.draw(t,wind,camera.position);
      updateVane?.(t);
      station?.update(t,ocean.U.sunDir.value.z,camera.position);
      const loadSubject=subjectId&&visitors.cameraSubject(subjectId)?subjectId:animalId;
      const loadId=loadSubject==='gull'?'gull-1':loadSubject;
      remote.npc.inspectLoads(showForces.checked?loadId:null);
      loads.begin(camera);
      const diverLoads=showForces.checked&&remote.npc.animals.get(loadId)?.kind==='diver';
      $('diverLoadChoice').hidden=!diverLoads;
      $('diverLoadKey').hidden=!diverLoads;
      if(showForces.checked){
        if(loadId){
          const group=visitors.cameraSubject(loadId),kind=remote.npc.animals.get(loadId)?.kind??'gull';
          loads.wildlife(group,kind,remote.npc.loads(loadId),$('diverLoadGroup').value,inspector?.selection(group));
        }else if(!npcSubject){
          drawForces(!poweredHull&&!drone?.active,s,subFrame,!!sub?.active,t,hullBlend,hullDisplay.previous);
          if(sub?.active){
            loads.load(sub.mesh,'Hull · contact moment',true,null,subFrame?.contactMoment,true);
            loads.load(sub.mesh,'Hull · total external moment',true,null,subFrame?.wetTorque);
          }else if(drone?.active){
            drone.drawLoads(loads);
          }else if(poweredHull){
            const group=poweredHull.group,propulsors=world.get('propulsorLoads'),buoyancy=world.get('buoyancyLoads');
            for(let i=0;propulsors&&i<propulsors.length;i+=6){
              loads.load(group,'Propeller '+(i/6+1)+' · thrust',false,propulsors.slice(i,i+3),propulsors.slice(i+3,i+6));
            }
            for(let i=0;buoyancy&&i<buoyancy.length;i+=6){
              group.worldToLocal(buoyancyPoint.fromArray(buoyancy,i));
              loads.load(group,'Hull · buoyancy',false,buoyancyPoint.toArray(),buoyancy.slice(i+3,i+6),true);
            }
            const lift=world.get('sternLiftWrench');
            if(lift)loads.load(group,'Hull · lift moment about origin',true,null,lift.slice(3),true);
          }
        }
      }
      loads.end(physicsTextLabels.checked);
      // The finely spaced water vertices must follow the vehicle at the waterline.
      surf.update(camera,profile.detail);
      scrub?.update(camera,profile.detail);
      const waterCenter=planetSelected||Object.hasOwn(islandViews,view)?camera.position:subject?.position??(sub?.active?sub.mesh.position:boat?.group.position??poweredHull?.group.position);
      ocean.dome.position.copy(camera.position);ocean.water.position.set(waterCenter?.x??focus[0],waterCenter?.y??focus[1],0);
      particleLighting.update(null,Math.min(1,hemi.intensity)*T.MathUtils.smoothstep(ocean.U.sunDir.value.z,-.10,.025));
      // The dome port can straddle the interface. The extra margin
      // covers neighbouring wave slopes and the local vessel's pressure wave.
      const eyeX=camera.position.x,eyeY=camera.position.y;
      const hullOrigin=tender?.group.position??ocean.U.boat.value;
      const hullDistance=Math.hypot(eyeX-hullOrigin.x,eyeY-hullOrigin.y);
      const nearHull=hullDistance<5;
      // A wave outside a porthole cannot submerge the cabin camera.
      const inCabin=motor&&viewMode==='motorCabin'&&!animalId;
      const surfaceBand=inCabin?0:nearHull?.92:.60;
      const eyeSurface=ocean.sampleSurface(eyeX,eyeY,true);
      if(inCabin)motor.group.worldToLocal(cabinEye.copy(camera.position));
      const eyeHeight=inCabin?cabinEye.z-motor.cabinSurfaceAt(cabinEye.x,cabinEye.y):camera.position.z-eyeSurface;
      const gpuViewport=sharedViewport?.selected;
      const modelicaOcean=sharedViewport?.backend==='modelica';
      const legacyEffects=!gpuViewport||drone?.active;
      updateLight(t,roomTime,legacyEffects);
      if(drawOcean&&(legacyEffects||gpuViewport)){
        const walking=closeDuck||towelView||Boolean(modelCamera);
        shadows.update(ocean.U.sunDir.value,camera.position,waterCenter??ocean.water.position,
          Boolean(motor&&waterCenter===motor.group.position),walking?guardBounds:null,
          gpuViewport&&Object.hasOwn(islandViewAim,view)?islandViewAim[view]:null);
      }
      // A free camera can cross the sea far outside the fine grid around the hull.
      if(Math.abs(eyeHeight)<surfaceBand&&hullDistance>9)ocean.water.position.set(eyeX,eyeY,0);
      if(eyeHeight<0){
        if(modelicaOcean)diveTextures.load();
        if(subFrame?.currentEnvironment||animalKind()==='diver')requestCurrentProbe();
        ambientFlow[0]=subFrame?.flow?.[0]??model?.get('currentEast')??.2;
        ambientFlow[1]=subFrame?.flow?.[1]??model?.get('currentNorth')??.04;
        ambientFlow[2]=subFrame?.flow?.[2]??0;
      }
      sediment.update(opticalTime,camera.position,eyeSurface,renderer.getPixelRatio(),currentModel,currentEnvironment,ambientFlow);
      reef.update(camera.position,opticalTime);
      cave.update(camera.position);
      updateWreckSites(camera.position,eyeSurface,collisionToggle.checked);
      probe?.mark('environment effects');
      if(running&&!document.hidden){
        const entries=legacyEntries?legacyEntries(course.committee,opticalTime):race.get('impacts.events');
        presentEntries(entries,opticalTime,underwaterMix(eyeHeight),wind,profile.spray);
      }
      if(drawOcean&&legacyEffects&&eyeHeight>=-surfaceBand-(profile.shafts?12:0))ocean.updateWhitecaps(renderer,eyeX,eyeY,
        model?.get('currentEast')??.2,model?.get('currentNorth')??.04);
      if(drawOcean&&legacyEffects)caustics.update(opticalTime,profile.detail>0);
      probe?.mark('foam and caustics');
      const storm=stormWeather();
      const cloudFog=clouds(ocean.U.cloudTravel.value,camera.position,storm,ocean.U);
      rain.visible=false; // Optical reflection and refraction targets exclude foreground streaks.
      // The underwater shader computes the view through the surface from the sky.
      // Its opaque submerged pass never samples the planar capture targets.
      // The waterline refraction pass shares the eye camera and can see inside the mask.
      const face=diverEye&&subject.userData.exteriorOnly;
      if(face)face.visible=false;
      // The main view can only sample a capture produced for this draw.
      ocean.U.planarCapture.value=0;
      if(reflectionView!==viewMode){
        reflectionView=viewMode;
        reflectionBudget.pause();
      }
      // At the split waterline the mirror near plane can pass behind the
      // eye. Use sky radiance there and avoid another full scene traversal.
      let modelicaReflectionScale=0,modelicaRefractionScale=0;
      if(drawOcean&&!profile.skipCaptures&&eyeHeight>surfaceBand&&(!gpuViewport||modelicaOcean)){
        let reason;
        if(reflectionCrowded!==denseFleet){
          reflectionCrowded=denseFleet;
          if(denseFleet&&reflectionBudget.level===0){reflectionBudget.reset(1);reason='crowded fleet';}
        }
        reason??=frame?.gapMs>0?reflectionBudget.sample(frame,running&&playbackRate===1):undefined;
        const tier=captureTier();
        if(reason)logResponsiveness({type:'water-reflections',tier:tier.label,reason});
        if(tier.captures){
          if(modelicaOcean){
            modelicaReflectionScale=profile.capture*(tier.compact?.75:1);
            if(tier.refraction)modelicaRefractionScale=modelicaReflectionScale;
          }else ocean.capture(renderer,camera,submergedScenery,bottom.geometry,tier.compact,tier.refraction);
        }
      }else reflectionBudget.pause();
      if(drawOcean&&modelicaOcean&&eyeHeight<=surfaceBand&&profile.refraction&&captureTier().refraction&&eyeHeight> -35){
        modelicaRefractionScale=profile.capture*(captureTier().compact?.75:1);
      }
      probe?.mark('water captures');
      rain.visible=(currentRain()>0||currentSnow()>0) && eyeHeight>=-surfaceBand;
      rain.material.uniforms.precipitationSnow.value=activeWeather?.derived?.snowMix??0;
      rain.material.uniforms.precipitationGain.value=activeWeather?.derived?.precipitationGain??1;
      if(rain.visible)rain.material.uniforms.rainWind.value.set(...wind);
      probe?.mark('weather display');
      const radioCruiser=motor??backgroundCruiser;
      if(radio&&!radio.paused&&radioCruiser?.group.visible)placeRadio(radioCruiser.cabinObjects.get('radio'),camera);
      const engineBoats=[...litBoats,...remote.engineBoats,...(npcTraffic?.cruisers??[])];
      const wetSound=underwaterMix(eyeHeight);
      listening.voices.clear();
      chorale.update(performance.now(),localDucks,duckSong.value==='chorale'?microduckId:undefined,camera,remote.hasPeers,running&&!starting&&!document.hidden);
      listening.update({time:now/1000,ducks:localDucks,controlled:microduck,self:remote.duckRadio.self,mode:duckSong.value,
        camera,scene,music:musicRadio.spectrum,cabin:radio&&!radio.paused?placeRadio?.spectrum:undefined,
        open:hud.activePanel==='instruments'&&$('duckSensors').open,playing:running&&!starting&&!document.hidden});
      audio.hoistWater(motor?remote.lifts.local:null,remote.lifts.remote,ocean.sampleSurface,camera,wetSound,running&&!document.hidden);
      const onboard=motor&&!animalId&&['motorCabin','motorHelm','motorCockpit'].includes(viewMode);
      const pumping=onboard&&running&&!cruiserPowerLost&&bilgeOn;
      audio.bilgeSound(pumping,viewMode==='motorCabin');
      audio.motorSound(motor??tender,engineBoats,camera,wetSound,running,shaftCommand,playbackRate);
      audio.droneSound(drone,npcTraffic?.droneAudio.length?[...remote.drones,...npcTraffic.droneAudio]:remote.drones,camera,wetSound,running&&!document.hidden);
      audio.updateEntityAudio(camera,wetSound,running&&!document.hidden);
      audio.submarineSound(sub,camera,wetSound,running&&!document.hidden,remote.submarines);
      if(audio.enabled){
        const singer=eyeHeight<0&&running&&audio.audible?visitors.nearestHumpback(camera.position,70):undefined;
        if(singer){
          whaleDirection.subVectors(singer,camera.position);
          const range=whaleDirection.length();
          const pan=range>0?Math.max(-1,Math.min(1,whaleDirection.dot(listenerRight.set(1,0,0).applyQuaternion(camera.quaternion))/range)):0;
          audio.whaleSong(range,pan,-eyeHeight,running);
        }else audio.whaleSong(Infinity,0,0,false);
      }
      if(audio.audible){
        const sailLuff=running&&cat&&s&&targetSelect.value==='boat'?model.get('sailLuff'):null;
        audio.update(model?.get('cupSpeed')??Math.hypot(...wind),storm,eyeHeight,
          sailLuff,s,t,playbackRate);
        const ownHull=!subject&&!animalId&&!sub?.active&&!drone?.active;
        let waterSpeed=ownHull?((motor||tender)?world.get('engine')[1]:s?.[10]):undefined;
        if(ownHull&&cat&&s&&model.has('ve')&&model.has('vn')){
          const [ve,vn,currentEast,currentNorth]=model.getMany(['ve','vn','currentEast','currentNorth']);
          if([ve,vn,currentEast,currentNorth].every(Number.isFinite))waterSpeed=Math.hypot(ve-currentEast,vn-currentNorth);
        }
        audio.water(running&&!document.hidden?ocean.sampleSurface:null,opticalTime,eyeX,eyeY,
          ocean.U.tide.value,eyeHeight,true,waterSpeed,hullDistance,
          sub?.active&&!subject&&!animalId?sub.mesh.position:ownHull?localHull?.position:undefined,cat,course.committee.position);
      }
      probe?.mark('audio updates');
      const waterFog=inCabin&&eyeHeight<0?cabinWaterFog:underwaterFog;
      probe?.mark('view state');
      const programsBefore=probe?renderer.info.programs?.length:undefined;
      const texturesBefore=probe?renderer.info.memory.textures:undefined;
      const surfaceOnly=drawOcean&&!modelicaRefractionScale&&eyeHeight>surfaceBand&&ocean.U.tide.value>=0;
      const terrainDrawRange=surfaceOnly&&bottom.geometry.userData.reflectionRange;
      const submergedVisible=submergedScenery.visible;
      if(surfaceOnly)submergedScenery.visible=false;
      if(terrainDrawRange)bottom.geometry.setDrawRange(terrainDrawRange.start,terrainDrawRange.count);
      try{
        if(drawOcean){
          if(gpuViewport){
            const environment={tide:ocean.U.tide.value,sun:ocean.U.sunDir.value,sunLight:sun,moonlight,
              seaState:$('seaState').valueAsNumber,simulationTime:t,quality:selector.value,
              water:{swell:ocean.U.swell.value,center:ocean.U.swellCenter.value,
                wind:Math.hypot(...wind)*ocean.U.rippleScale.value,reflections:!profile.skipCaptures}};
            if(modelicaOcean)Object.assign(environment,{
              eyeHeight,waveTime:opticalTime,waves:ocean.readIncidentWaveFrame(),bed:island.userData.bed,
              beacon:station?.beacon,rain:rain.visible?rain:undefined,breakers:profile.breakers,shafts:storm?0:profile.shafts,
              clouds:{volume:ocean.U.vaporField.value,travel:ocean.U.cloudTravel.value,storm,detail:profile.detail},
              reflectionScale:modelicaReflectionScale,refractionScale:modelicaRefractionScale,
              lights:sub?.mesh.visible?piccardLamps:undefined,
            });
            sharedViewport.draw(scene,camera,environment);
          }
          else drawWaterCamera(scene,camera,{waterFog,airFog:cloudFog,renderBelow,eyeHeight,
            band:surfaceBand,physicalPort:subFpv?opticalPort:null});
        }
        planetViewport.visible(planetSelected&&!trainer.dialog.open,globeBlend);
        if(planetSelected&&globeBlend>0&&!trainer.dialog.open)planetViewport.draw(camera,ocean.U.sunDir.value,{
          volume:ocean.U.vaporField.value,travel:ocean.U.cloudTravel.value,storm,visible:$('showPlanetClouds').checked,
          forecast:activeWeather?.clouds,low:activeWeather?.values.low,
        });
        drawPlanetMarkers(camera,planetSelected&&globeBlend===1&&planetZoom>=25000&&!planetFlight&&!trainer.dialog.open);
        probe?.mark('main scene render');
      }finally{
        submergedScenery.visible=submergedVisible;
        if(terrainDrawRange)bottom.geometry.setDrawRange(0,Infinity);
        if(face)face.visible=true;
      }
      if(probe&&drawOcean){
        const {calls,triangles}=renderer.info.render;
        renderContext={camera:viewMode,eyeHeight,hullDistance,reflection:reflectionLabel(),disabledEffects,
          calls,triangles,newPrograms:(renderer.info.programs?.length??0)-(programsBefore??0),
          newTextures:renderer.info.memory.textures-texturesBefore};
        if(s){
          const angle=Math.atan2(s[189],s[186]),side=Math.abs(angle)>.12?Math.sign(angle):0;
          renderContext.sailing={heading:s[2],rudder:s[7],mainsheet:s[6],boomAngle:angle,windVane:s[30]};
          if(side&&previousSailSide&&side!==previousSailSide){
            const event={type:'sail-crossing',endMs:performance.now(),time:t,...renderContext.sailing};
            performanceTimeline.maneuver(event);logResponsiveness(event);
          }
          if(side)previousSailSide=side;
        }
      }else previousSailSide=undefined;
      if(showNameplates)nameplates.draw(camera,drawOcean?nameplateEntries:[],now,innerWidth,innerHeight);
      const diagnosticRenderer=gpuViewport?sharedViewport.diagnosticRenderer:renderer;
      if(drawOcean&&diagnosticRenderer&&coneToggle.checked)drawCameraCones(view,diagnosticRenderer);
      if(drawOcean&&diagnosticRenderer&&collisionToggle.checked){
        drawCollisions(diagnosticRenderer);
        probe?.mark('collision shapes');
      }
      if(drawOcean&&diagnosticRenderer&&inertiaToggle.checked)drawInertia(diagnosticRenderer);
      if(drawOcean&&physicsEnabled){
        const inspected=(agibotWalking?agibotPreview?.group:subject)??(sub?.active?sub.mesh:drone?.active?drone.group:
          animalId?visitors.cameraSubject(animalId):poweredHull?.group??boat?.group);
        const swimmer=inspected?.userData.swimmer;
        const sailing=inspected&&inspected===boat?.group;
        const kind=sailing?'boat':isMicroduckSubject(inspected)?'microduck':inspected===sub?.mesh?'sub':inspected===drone?.group?'drone':
          inspected===poweredHull?.group?'motorboat':swimmer?.kind??animalKind()??view.split('-')[0];
        const showHulls=$('physicsHulls').checked;
        const showRig=$('physicsRig').checked,rig=sailing?boat.inspection:null;
        if(rig&&showRig&&cat&&!hasClothPanels&&!rig.battens&&sailFields.battens.every(name=>model.has(name))){
          const data=model.getMany(sailFields.battens);
          rig.battens=[data.slice(0,4),data.slice(4,8)];
        }
        if(sailing&&(showHulls||cat&&waveGrids.checked)&&(!inspectionHull||inspectionTime!==t)){
          if(hullInspectionFields.every(name=>model.has(name))){
            const [stations,fractions,separation,volume,heights]=model.getMany(hullInspectionFields);
            const [fineStations,fineVolume]=cat&&refinedHullInspectionFields.every(name=>model.has(name))?
              model.getMany(refinedHullInspectionFields):[];
            inspectionHull={stations:fineStations??stations,fractions,separation,volume:fineVolume??volume,heights};
            inspectionTime=t;
          }
        }
        if(inspected){
          const body={group:inspected,kind,rig,thrust:kind==='sub'?subFrame?.thrust:null,
            strips:showHulls&&kind==='motorboat'?cruiserInspectionFields.map(name=>world.get(name)):null,
            hullPoints:showHulls&&kind==='motorboat'?world.get('buoyancyLoads'):null};
          if(currentToggle.checked&&(kind==='diver'||kind==='sub'&&inspected===sub?.mesh)){
            requestCurrentProbe();requestArrowCurrent();
            const environment=kind==='sub'?subFrame?.currentEnvironment:currentEnvironment;
            if(currentModel&&environment?.every(Number.isFinite)){
              const anchor=inspected.position.toArray();
              const same=currentSubject===inspected&&currentSample&&Math.hypot(...anchor.map((v,i)=>v-currentSample.position[i]))<1.8;
              if(!same||now-currentAt>=airflowInterval){
                priorCurrent=same?currentSample:null;
                currentSubject=inspected;
                currentSample=sampleCurrent(arrowCurrent??currentModel,anchor,environment,wildlifeBed,ocean.sampleSurface);
                currentAt=now;
              }
              body.current={...currentSample,label:kind,previous:priorCurrent,anchor,blend:Math.min(1,(now-currentAt)/airflowInterval)};
            }else body.currentMessage=currentFailed?'Water current samples unavailable':currentModel?'Waiting for water current inputs':'Loading water current samples';
          }
          if(airflowToggle.checked&&(sailing||kind==='drone'&&inspected===drone?.group)){
            if(!airflowLoad)airflowLoad=loadInstance('AirflowProbe',{}).then(instance=>{airflowModel=instance;})
              .catch(error=>{airflowFailure=error;console.warn('Airflow probes',error);});
            if(airflowModel){
              const rotor=kind==='drone';
              const heightOffset=rotor?0:cat?2.6:1.1;
              if(!airflowFrame||airflowFrame.rotor!==rotor||now-airflowAt>=airflowInterval){
                previousAirflow=airflowFrame?.rotor===rotor?airflowFrame:null;
                if(rotor&&drone.wakeGeometry){
                  const position=drone.position;
                  const ambient=world?.get('wind.droneWind')??windField.get('droneWind');
                  airflowFrame=sampleAirflow(airflowModel,position,ambient,{rotors:{...drone.wakeGeometry,
                    traffic:remote.rotorWakes(position,now,npcTraffic?.droneWakes),source:drone.wakeSource()}});
                }else if(sailing){
                  const [east,north,yaw,heave]=s;
                  airflowFrame=sampleAirflow(airflowModel,[east,north,heave+heightOffset],[...wind,0],{
                    sailPeers:peerCollisionSamples,sailNpcs:npcTraffic?.contacts,catamaran:cat,
                    sailSource:[1,east,north,yaw,extra[4],extra[5],extra[6],heave,Number(cat)]
                  });
                }
                airflowAt=now;
              }
              if(airflowFrame?.rotor===rotor){
                const {x,y,z}=inspected.position;
                body.airflow={...airflowFrame,previous:previousAirflow,blend:Math.min(1,(now-airflowAt)/airflowInterval),
                  anchor:[x,y,z+heightOffset]};
              }
              else body.airflowMessage='Airflow samples unavailable for this vehicle';
            }else body.airflowMessage=airflowFailure?'Airflow samples unavailable':'Loading airflow samples';
          }
          const probes=cat&&sailing?world?.get('hydroSurfaceProbes'):null;
          if(probes?.length){
            const stamp=world.get('sectionStamp');
            const points=stamp===undefined?probes:pontoonTrace(probes,stamp,now,running);
            body.probes={points,sections:points.length/6};
          }
          if(kind!=='microduck'&&waveGrids.checked){
            const water=body.water={tide:ocean.U.tide.value,
              surfaceAt:(east,north)=>ocean.sampleSurface(east,north,true)};
            if(body.probes)water.pontoons=body.probes;
            if(swimmer){
              water.swimmerKind=swimmer.kind;
              water.swimmer=ocean.swimmerWater.inspection(swimmer.kind,swimmer.id);
            }
            if(waveLayer.value==='contours')water.swimmers=ocean.swimmerWater.inspections();
            if(previousSurface?.tile)water.wind={values:previousSurface.tile,length:64};
            if(!world&&lastWaveFrame){
              const {height,wake,origin:[east,north],period:length}=lastWaveFrame;
              water.wind={values:height,subtract:wake,east,north,length,advected:true};
            }
            if(world?lastHullHeight:lastWaveFrame?.wake)water.wake=ocean.readWakeGrid();
            const localHull=sailing||inspected===poweredHull?.group;
            const showBowGrid=waveLayer.value==='near'||waveLayer.value==='all';
            if(world&&localHull&&showBowGrid&&ocean.U.bowAvailable.value){
              hullGridSamples??=new Float32Array(32*32);
              ocean.readBowGrid(hullGridSamples);
              const {x:east,y:north,z:heading}=ocean.U.boat.value;
              water.near={values:hullGridSamples,east,north,cos:Math.cos(heading),sin:Math.sin(heading),
                length:ocean.U.bowLength.value,local:true,height:0,baseAt:ocean.sampleSurface,
                sources:world.get('bowSources')};
            }
          }
          if(!body.probes&&showHulls&&sailing&&inspectionHull?.heights){
            const strips=world?.get('waves.sourceStrips')??lastWaveFrame?.strips;
            if(strips)body.probes={strips,heights:inspectionHull.heights,count:inspectionHull.separation>0?12:6};
          }
          if(body.strips?.[0]){
            body.stripWater=world.get('panelSea');
            body.stripPose=world.get('cruiserStripPose');
          }
          let sections=sailing?inspectionHull:null;
          if(showHulls&&kind==='motorboat'&&inspected===poweredHull?.group){
            const vertices=world.get('cruiserContactVertices')??world.get('contactHull');
            if(vertices)sections={vertices,ring:vertices.length===96*3?8:7};
          }
          inspector.draw(camera,body,{hulls:showHulls,rig:showRig,labels:physicsTextLabels.checked,names:physicsAllLabels.checked,water:waveGrids.checked,waveLayer:waveLayer.value},sections);
        }else{
          inspector.reset();
          physicsCanvas.getContext('2d').clearRect(0,0,physicsCanvas.width,physicsCanvas.height);
          $('physicsStatus').textContent='';
        }
      }
      if(!mastPanel.hidden&&now-lastMastPreview>=250){
        fromMast(rig=>rig.preview(Number($('mastPort').value),$('mastImage')));
        lastMastPreview=now;
      }
      probe?.mark('overlays and mast preview');
      drawCruiserFeeds(now);
      drawDroneSensors(now,t);
      if(stationAircraft){stepGroundMission(stationAircraft);publishGroundTelemetry(t);}
      if(sub?.active&&!sub.breached&&$('subOptical').open)drawOpticalCamera(now,t);
      else discardOpticalRead();
      probe?.mark('sensor renders');
      if(world){
        if(boat)hullDisplay.restore(boat.group);
        committeeDisplay.restore(course.committee);
        if(drone)flightDisplay.restore(drone.group);
        if(motor)motorDisplay.restore(motor.group);
      }
      if(!starting)updateRunStats(now,t);
      if(frameTest)measureFrame(drawStartedAt,t);
      document.body.dataset.eyeDepth=camera.position.z.toFixed(2);
      const tenderSpeed=tender?world.get('engine')[1]:undefined;
      let brief=tenderSpeed===undefined?diverBrief:(knotsPerMetrePerSecond*tenderSpeed).toFixed(1)+' kn';
      if(drone?.active){
        const [e,n,z]=drone.position;
        brief='Altitude '+z.toFixed(1)+' m';
        if(drone.landing&&!drone.disarmed&&(drone.landingState===4||drone.onCarrier)){
          automaticCut=true;
          droneArmed(false);
        }
        if(drone.takingOff&&!drone.climbToTakeoffHeight(padTarget(takeoffPad))){flightControl.value='0';flightControl.onchange();}
        const status=$('flightModeStatus'),modeStatus=drone.disarmed?(automaticCut?'Landed · disarmed':
          flightControl.value==='takeoff'?'Auto takeoff ready · arm to launch':'Disarmed'):drone.takingOff?'Climbing to launch height':
          drone.onCarrier?'On helipad · climb to launch':
          (['','Searching for helipad','Helipad acquired · aligning','Helipad acquired · descending','Landed'][drone.landingState]??'');
        const flightStatus=missionPhase==='complete'?'Mission complete · holding':missionPhase==='active'?
          'Mission waypoint '+(missionSequence+1)+' / '+missionWaypoints.length:modeStatus;
        if(status.textContent!==flightStatus)status.textContent=flightStatus;
        const telemetry=['E '+e.toFixed(1)+' m','N '+n.toFixed(1)+' m','Altitude '+z.toFixed(2)+' m','Drag '+Math.hypot(...drone.drag).toFixed(2)+' N'];
        if(drone.manual&&flightControl.value!=='0')telemetry.push('Throttle '+Math.round(100*drone.throttle)+'%');
        const wash=physicsEnabled?drone.wakeLoad():null;
        if(wash){
          const [wind,wrench]=wash;
          telemetry.push('Rotor wake '+Math.hypot(...wind).toFixed(1)+' m/s','Thrust loss '+Math.hypot(...wrench.slice(0,3)).toFixed(1)+' N');
        }
        $('readout').textContent=telemetry.join(' · ');
      }
      if(sub?.active){
        const f=sub.frame, power=$('subBattery');
        const [charge,volts,amps]=f?.battery??[];
        power.hidden=sub.breached||![volts,amps,charge].every(Number.isFinite);
        if(!power.hidden){
          const value='Battery '+volts.toFixed(1)+' V · '+amps.toFixed(1)+' A · '+Math.round(100*charge)+'%';
          if(power.value!==value)power.value=value;
        }
        if(sub.breached){
          const fill=f?.flood?.[1]??0;
          $('readout').textContent='Hull breached · '+Math.round(fill*100)+'% flooded · Power offline';
        }else if(sub.seatedOnLift){
          $('readout').textContent='Aboard '+remote.playerName(liftOwner)+' · Pilot controls resume when the hoist releases at water level';
        }else if(sub.error || !f?.estimate){
          $('readout').textContent=sub.error||'Starting underwater navigation…';
        }else{
          const estimate=f.estimate;
          const readout=[
            f.time.toFixed(2)+' s',
            'Est. depth '+(-estimate[2]).toFixed(2)+' m',
            estimate[15]+' features',
            estimate[16]+' matches',
            estimate[12]+' keyframe'+(estimate[12]===1?'':'s')
          ];
          const closures=estimate[13];
          if(closures)readout.push(closures+' loop closure'+(closures===1?'':'s'));
          updateSurveyButton();
          const site=wreckSites[f.surveySite-1];
          if(sub.manual)readout.unshift('Manual');
          else if(site)readout.unshift(site.name+(f.surveyDone?' survey complete':' · Waypoint '+f.waypoint+'/'+f.waypointCount));
          else readout.unshift('Selecting survey');
          brief=[sub.manual?subMode.selectedOptions[0]?.textContent:site?.name,(-estimate[2]).toFixed(1)+' m deep',Number.isFinite(charge)?Math.round(100*charge)+'% battery':''].filter(Boolean).join(' · ');
          $('readout').textContent=readout.join(' · ');
        }
      }
      const briefOutput=$('hudBrief');
      if(briefOutput.value!==brief)briefOutput.value=brief;
      if(hud.compact){
        const compactReadout=$('hudCompactReadout');
        const sailing=hasBoat&&!animalId&&!microduck&&!drone?.active&&!sub?.active;
        const sailSpeed=sailing?(courseDial?.boatSpeed??s?.[10]):undefined;
        // One line for a sailor: speed, apparent wind, the next mark and the time to the start.
        // The masthead cups read apparent wind. Without them the line gives the true wind and says only 'Wind'.
        const cups=sailing&&model?.has('cupSpeed'),apparent=cups?model.get('cupSpeed'):Math.hypot(...wind);
        const compactBrief=Number.isFinite(sailSpeed)?[
          (knotsPerMetrePerSecond*sailSpeed).toFixed(1)+' kn',
          (cups?'AW ':'Wind ')+(knotsPerMetrePerSecond*apparent).toFixed(0)+' kn',
          courseTarget?courseTarget.label+' '+courseTarget.bearing+' '+Math.round(courseTarget.range)+' m':''].filter(Boolean).join(' · '):
          (brief||$('readout').textContent).split(' · ',3).join(' · ');
        if(compactReadout.value!==compactBrief)compactReadout.value=compactBrief;
        // The time to the start has its own button at the end of the line, which opens the race panel.
        const raceClockButton=$('hudRaceClock'),next=sailing?courseDial?.timing?.next:undefined;
        const clockText=next?next.replace(/^Next start/,'Next').replace(/^Starts in/,'In'):'';
        if(raceClockButton.textContent!==clockText){
          raceClockButton.textContent=clockText;
          raceClockButton.setAttribute('aria-label',next?next+'. Race panel':'Race panel');
        }
        raceClockButton.hidden=!next;
      }
      document.body.dataset.runtime=mode??'fleet';document.body.dataset.simTime=t;document.body.dataset.east=focus[0];
      if(starting)finishStartup();
      drawCockpit();
      probe?.mark('HUD');
      const drawEndedAt=performance.now();
      lastDrawMs=drawEndedAt-drawStartedAt;
      if(probe)probe.end(drawEndedAt,t,{inlinePhysicsMs,renderContext,waveFieldMs,npcDrawMs,wildlifeDrawMs,networkFrameMs,
        audio:{effects:audio.timing(),music:musicRadio.timing()}});
      performanceTimeline.tick(drawEndedAt);
      // A selected shared viewport draws in its own context.
      if(!sharedViewport?.selected)frames.submitted();
      requestAnimationFrame(drawFrame);
    }catch(error){clearInterval(physicsTimer);throw error;}
  }
  const drawFrame=guardedFrame(draw,error=>starting?showStartupError(error):showPageError(error));
  if(world){
    world.setAfterAdvance((t,wallMs,serviceMs,steps,profile,startMs,endMs)=>{
      if(starting||!running||(document.hidden&&!backgroundFlight()))return;
      recordPhysics({kind:'World worker batch',time:t,steps,startMs,endMs,wallMs,serviceMs,
        profile,contacts:profile?contactLoads(profile.droneContacts):undefined});
      const now=performance.now();
      if(drone?.active&&!stationAircraft)publishGroundTelemetry(t);
      // Use committed physics whenever Chrome is drawing the tab irregularly.
      // The send rate is bounded and unchanged samples never renew contacts.
      publishMeasuredPose(now,t);
      if(remote.hasPeers&&remote.npc.host){
        remote.seaTime(t,now,false);
        remote.syncCourse(now,race);
      }
      if(!frameTest?.headroom&&playbackRate<=1){
        // Refill a lagging solver at the next completed batch, even when the
        // overlay or water renderer is missing frame slots. Wall credit still
        // limits submissions to realtime.
        const onlineRefill=speedSelect.disabled&&world.scheduledSteps===0;
        const mobileRefill=mobile&&mode==='sailing';
        if(!(onlineRefill||mobileRefill)||acc+(now-physicsWall)*.001<(onlineRefill?.02:.04))return;
      }
      if(frameTest?.headroom&&!frameTest.duck)visitors.advanceHost(t,now);
      advanceWorld(now);
    });
    // A slow GPU can leave the solver idle for several batches between frames.
    physicsTimer=setInterval(()=>{
      const now=performance.now();
      if(!starting&&running&&(!document.hidden||backgroundFlight())&&now-physicsWall>=25){
        try{advanceWorld(now);}catch{clearInterval(physicsTimer);} // draw reports worker faults
      }
    },25);
    cleanup(()=>clearInterval(physicsTimer));
  }
  requestAnimationFrame(drawFrame);
}
function showStartupError(error){
  showPageError(error,{title:'Unable to start simulator'});
  if(document.body.dataset.renderer?.endsWith('-error')){
    const address=new URL(location.href),link=document.createElement('a');
    address.searchParams.set('renderer','three');
    link.href=address.href;
    link.textContent='Open with Three.js';
    $('startupStatus').append(' ',link);
  }
}
run().catch(showStartupError);
