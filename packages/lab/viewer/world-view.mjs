import {createProfiledWorker} from './worker-profile.mjs';
import vehicleSpecs from './generated/fleet.json' with {type:'json'};
import {bowFoamGrid} from './generated/scene-projections.mjs';
import {enuEulerQuaternion,worldRenderPose,yawOf} from './render-system.mjs';
import {sailingStart,startGate,windBearing,windSpeed,wreckApproach} from './harbor-sites.mjs';
// Views share one committed worker snapshot, so every mesh uses the same clock.
import {boatFields,optionalSailOutputs} from './board/sail-battens.mjs';
import {boatInertiaFields,cruiserInertiaFields,droneInertiaFields,subInertiaFields} from './inertia-view.mjs';
import {hullInspectionFields,refinedHullInspectionFields,cruiserInspectionFields} from './physics-view.mjs';
const group=(prefix,names)=>names.split(' ').map(name=>prefix+'.'+name);
function flightStartParameters({position,quaternion,velocity,angularVelocity}){
  const parameters={'drone.airborneStartAltitude':position[2]};
  for(const [name,values] of Object.entries({origin:position.slice(0,2),airborneStartQuaternion:quaternion,
    airborneStartVelocity:velocity,airborneStartAngularVelocity:angularVelocity})){
    values.forEach((value,index)=>{parameters['drone.'+name+'['+(index+1)+']']=value;});
  }
  return parameters;
}
const sailingOutputs=[
 ...new Set([...boatFields,...'noGo tack leg windEast windNorth currentEast currentNorth foilX ballastX ballastY swellK swellBearing swellAmplitude swellPhase mainCar jibCar ve vn yawRate exposedSheetSag shroudTail sailTail sailLuff mainClewOffset stayPath downhaulTension vangTension leechSpeed mainTension rigForce foilLoad foilArm peerContact waterFraction waterStamp'.split(' ')].map(n=>'boat.'+n)),
];
const environmentOutputs=[
 ...group('race','utc nextStart countdown stage elapsed lapTime markWrench markPose launchPose deckState anchorPosition fairlead rode committeeEast committeeNorth windBearing pinEast pinNorth markEast markNorth'),
 ...group('wind','period field thunderArrival strikeBearing strikeFlash travelE travelN localEast localNorth'),
 ...group('waves','height driftE driftN period'),
 ...group('boatWater','tile tide wind'),
];
const hullInspectionOutputs=hullInspectionFields.map(name=>'boat.'+name);
// A boat's stations, widths and hull spacing: its parameters, read on every
// frame for the swimmer water. The pinned worker sends them only with the
// physics fields, so the open frame asks for those once.
const hullGeometryOutputs=group('boat','stationX beamHalf halfSpacing');
const flightOutputs=group('drone','position quaternion rotorAngle throttle attitude gps gpsVelocity dragBody aircraft.rotorGeometry.positionBodyFlu_m');
const flightNavigationOutputs=group('drone','estimatedPosition estimatedVelocity positionCovariance velocityCovariance estimatedWindENU windEstimateValid windCovariance');
const flightWakeOutputs=[...group('drone','rotorWakeWind rotorWakeWrench propellerRadius aircraft.thrustCoefficient_N_s2 aircraft.hoverRotorSpeed_rad_s aircraft.omegaMax'),'wind.droneWind'];
const droneContactOutputs=group('drone','droneContactParts droneContactFaces');
const launchContactOutputs=group('race','committeeContactVertices committeeContactFaces committeeFittingVertices fittingContactFaces committeePadGeometry committeeBoardGeometry');
const submarineOutputs=[...group('sub','surveyTelemetry position orientation propellerRPM cavitation current'),
 'estimate','sensor','ping'];
const boatInputs={manualHelm:'sailingManual',learnedSailing:'learnedSailing',rudderInput:'rudder',trimInput:'trim',vangInput:'vang',downhaulInput:'downhaul',outhaulInput:'outhaul',deckManual:'deckManual',
 mainCarInput:'mainCar',jibCarInput:'jibCar',jibTrimInput:'jibSheet',manualJibAssist:'manualJibAssist',mainsheetCommand:'mainsheetCommand',jibSheetCommand:'jibSheetCommand',
 jibHalyardInput:'jibHalyardInput',ballastManual:'ballastManual',ballastCmdX:'ballastX',ballastCmdY:'ballastY',traffic:'traffic',trafficTilt:'trafficTilt'};
const rigInputs=['trafficRigCapsules','trafficRigVertices','trafficRigRates','sceneRigCapsules','sceneRigVertices','sceneRigRates'];
const rigOutputs=group('boat','rigContactCapsules rigContactVertices rigContactRates');
export async function openWorld(mode='world',seaState=.45,omitWake=0,stepTicks=1,options={}){
 options.signal?.throwIfAborted();
 const vehicle=vehicleSpecs.find(item=>item.world==='ocean'&&item.runtime===mode),capabilities=vehicle?.capabilities;
 const hasBoat=mode==='world'||vehicle?.category==='sailboat';
 const hasSub=mode==='world'||vehicle?.category==='submarine',hasFlight=mode==='world'||vehicle?.category==='aircraft';
 const {engine:powered=false,sternLift:hasCabin=false,wake}=capabilities??{},singleBow=wake==='single'||wake==='planing';
 const workerUrl=new URL('./'+(options.raceCourse?'race-':'')+mode+'/ocean-world-worker.mjs',import.meta.url);
 workerUrl.search=new URL(import.meta.url).search;
 const worldName=mode==='habitat'?'Ocean habitat':mode==='world'?'Ocean world':vehicle?.label??mode;
 const worker=createProfiledWorker(workerUrl,worldName,worldName);
 let id=0,error,time=0;
 const pending=new Map();
 const state=new Map();
 const surveyView={camera:false,dvl:false,map:false,wakeSource:false,wakeSurface:!omitWake,physics:false,loads:false,rigContacts:false};
 function fail(reason){
   error=reason;
   for(const reply of pending.values())reply.reject(reason);
   pending.clear();
 }
 (options.signal??window).addEventListener(options.signal?'abort':'pagehide',()=>{
   worker.terminate();
   fail(options.signal?.reason??Error('Ocean view closed'));
 },{once:true});
 worker.onmessage=({data})=>{
   if(data.progress){options.onProgress?.(data.progress);return;}
   if(data.error){fail(Error(data.error));return;}
   const reply=pending.get(data.id);
   pending.delete(data.id);
   reply?.resolve(data);
 };
 worker.onerror=e=>fail(Error(e.message || `The ${mode} simulator worker failed to load or run (${workerUrl.pathname}).`));
 function send(message){
   return new Promise((resolve,reject)=>{
     if(error){reject(error);return;}
     pending.set(++id,{resolve,reject});
     worker.postMessage({...message,id});
   });
 }
 const initial={windSpeed:options.wind??windSpeed,windBearing:options.weatherBearing??windBearing,seaState,epoch:options.epoch??Date.now()/1000};
 const inputs=['seaState','raceStart'];
 if(hasBoat){
   Object.assign(initial,{sailingManual:1,vang:.5,downhaul:.5,outhaul:.65,manualJibAssist:1});
   inputs.push(...Object.values(boatInputs).filter(name=>!['jibHalyardInput','mainsheetCommand','jibSheetCommand','learnedSailing'].includes(name)),
     'finishAllowed','npcVessels','npcTilt');
   initial.finishAllowed=1;
 }
 if(powered)inputs.push('throttleLever','helmLever');
 if(hasCabin)inputs.push('traffic','trafficTilt','npcVessels','npcTilt');
 if(mode==='habitat')initial.animalPosition=[-5,0,0];
 if(hasSub){initial.subManual=1;inputs.push('subPilot');}
 if(hasFlight){
   initial.flightManual=1;
   initial.motorCut=Number(options.droneStart==='island-pad'||options.droneStart==='committee-pad');
   inputs.push('flightPilot','flightMode','racePilot');
 }
 if(hasFlight)initial.station=[-5,0];
 if(mode==='flight')inputs.push('peerDeck');
 const parameters={prevailingBearing:windBearing};
 if(hasFlight&&options.airborneState)Object.assign(parameters,flightStartParameters(options.airborneState));
 if(hasFlight&&options.droneStart==='committee-pad')parameters['drone.carrierLaunch']=true;
 if(hasFlight&&options.droneStart==='island-pad')parameters['drone.islandLaunch']=true;
 for(const [key,value] of Object.entries(startGate))parameters['race.'+key]=value;
 if(hasBoat){
   parameters['boat.launchSeaState']=seaState;
   for(const [key,value] of Object.entries(options.start??sailingStart(mode!=='sloop',windBearing,initial.windBearing)))parameters['boat.'+key]=value;
 }
 if(hasSub){
   const spawn=options.subStart??wreckApproach();
   for(const [i,value] of spawn.position.entries())parameters['sub.spawnPosition['+(i+1)+']']=value;
   for(const [i,value] of spawn.velocity.entries())parameters['sub.spawnVelocity['+(i+1)+']']=value;
   parameters['sub.spawnHeading']=spawn.heading;
 }
 if(powered&&options.motorStart){
   parameters.initialEast=options.motorStart.launchEast;
   parameters.initialNorth=options.motorStart.launchNorth;
   if(Number.isFinite(options.motorStart.launchHeading))parameters.initialHeading=options.motorStart.launchHeading;
 }
 const outputs=[...environmentOutputs,...(hasBoat?[...sailingOutputs,...hullGeometryOutputs]:['focus','swell','waterStamp','waterFraction']),
   ...(powered?['boatPose','engine','starterRemaining']:[]),...(hasSub?submarineOutputs:[]),...(hasFlight?flightOutputs:[])];
 const inertiaOutputs=[...(hasBoat?boatInertiaFields.map(name=>'boat.'+name):[]),
   ...(hasSub?subInertiaFields.map(name=>'sub.'+name):[]),...(hasFlight?droneInertiaFields.map(name=>'drone.'+name):[]),
   ...(hasCabin?cruiserInertiaFields:[])].filter(name=>!outputs.includes(name));
 const controlsToBind=[...new Set([...Object.keys(initial),...inputs])];
 const frame=await send({type:'open',outputs,inputs:controlsToBind,initial,parameters,omitWake,stepTicks,surveyMap:hasSub,sampledFields:true,surveyView:hasBoat?{...surveyView,physics:true}:surveyView,
   islandSolids:hasFlight?await options.islandSolids:undefined,
   breakingBows:mode==='world'||mode==='sailing'||Boolean(wake),singleBow,bowLength:bowFoamGrid(Number(hasCabin)).extent,warmSolver:options.warmSolver,
   reportProgress:Boolean(options.onProgress),
   optionalInputs:['courseBuoyCount','courseLayout','courseLength','courseRoute','courseFinish','useFleetCourse','fleetBuoys','fleetCommittee',...(hasSub?['peerCruisers','peerLiftStates','subFlood','subBallastTrim']:[]),...(hasCabin?['peerSubs','driveMode','autoTabs','tabCommand']:[]),...(hasBoat&&mode!=='sloop'?['jibHalyardInput','vmgPenaltySide','collisionRank',...rigInputs]:[]),...(hasBoat?['sailVortexLattice','mainsheetCommand','jibSheetCommand','learnedSailing']:[]),...(capabilities?.anchor?['lowerAnchor']:[]),...(capabilities?.bilge?['bilgePump']:[]),...(hasCabin?['startEncounter','encounterTargets','wiperSwitch','droneLandingLoad','sternLiftGoal','sternLiftOccupied']:[]),...(hasFlight?['rotorWakeTraffic','droneTraffic','vesselDecks','autoLand','landingCue','landingRange','stationUp','droneStationHold']:[]),'animalJoints','animalTraffic','swimmerWater','animals','seaClockOffset','windAnchor','peerWake','idleCamera','imagingSonar','omitWake','subMode','subAttitudePilot','subHoist','subHoistUp','subHoistQuaternion','subHoistAngularVelocity'],
   optionalOutputs:[...(hasBoat?[...group('boat','origin rigMoment activeVortexWakeRows activeSailAerodynamics foilLift jibWorkingSide sceneContact rigPeerContact rigSceneContact'),...rigOutputs]:[]),...(hasSub?group('sub','contactMoment wetTorque velocity yawRate'):[]),...(hasCabin?group('propulsion','propellerCenter rudderCenter propellerForce rudderForce shaftReaction'):[]),...(hasCabin?['sternLiftState','sternLiftPose','sternLiftBottomPose','sternLiftWrench','sternHoistCable','sternHoistSeated']:[]),'shortWaves',hasCabin?'bowProfile':'boat.bowProfile','swellOmega','wind.gustEast','wind.gustNorth','waves.sourceStrips','bowSources','bowSpeed','bowFrame','sternFoamTrail',...inertiaOutputs,
     ...launchContactOutputs,...(mode==='whaler'?['boat.yawRate','boat.slip']:[]),...(powered?['contactHull','contactFaces','engineIdleTime','engineOffAfter','engineRunning',
       'propellerWetFraction','shaftRpmAhead','propulsorLoads','buoyancyLoads','inertiaState']:[]),
     'boatWater.gridStamp',...(capabilities?.fuel?['fuelState']:[]),...(capabilities?.bilge?['bilgeState']:[]),
     ...(capabilities?.anchor?['anchorState','anchorHolding','anchor.horizontalSpeed','anchorGuide']:[]),
     ...(hasSub?['subFloodState','sub.batteryTelemetry','sub.tankLitres','sub.pilotPitchLimit',...group('sub.ocean','tide wind bearing tidalEast')]:[]),
     'race.dockState','race.impacts.events','race.flag.vertex','race.earlyStart','race.finishUtc','race.heatStart','race.startGateEnds','race.committeeMastTop','race.committeeMastX',
     'race.render.id','race.render.meshId','race.render.pose','race.externalCourse',
     ...(mode==='whaler'?['render.id','render.meshId','render.pose']:[]),
     'race.useFleetCourse','race.markVelocity','race.buoySpeed','race.activeBuoys','race.buoyEast','race.buoyNorth','race.courseLeg','race.finishGateEnds',
     ...(hasBoat&&mode!=='sloop'?['boat.ballastTrapezeReach','boat.travelerEase','boat.travelerTension','boat.travelerSag','boat.travelerMounts','boat.jibSheet','boat.jibSheetPins','boat.jibSheetLoads','boat.rightingSide','boat.mastStations','boat.mainGooseneck','boat.mainBlockPins','boat.mainBlockClearance','boat.blockStack','boat.mastBend','boat.forestayPath','boat.forestayTension','boat.jibHalyardTension','boat.mastRake','boat.mastRotation','boat.rigCollision',
       'boat.sheetPath','boat.forestayCordAnchor',...optionalSailOutputs.map(name=>'boat.'+name)]:[]),
     ...(hasBoat?[...hullInspectionOutputs,'boat.sailWind','boat.deckZ','boat.pontoonContactVertices','boat.pontoonContactFaces','boat.platformContactCorners']:[]),
     ...(hasBoat&&mode!=='sloop'?['hydroSurfaceProbes','sectionStamp',...refinedHullInspectionFields.map(name=>'boat.'+name)]:[]),
     ...(hasCabin?[...cruiserInspectionFields,'driveState','dynamicSupport','driveGeometry','panelSea','cruiserContactVertices','cruiserContactFaces','cabinContactVertices','cabinContactFaces','encounterShark','structuralImpact','hullIntegrity','flooding',...['encounter.deck','boat.encounter.deck'].flatMap(prefix=>group(prefix,'bowDepth deckDepth intoCabin')),'damagePanels','encounterHealth','boatDamage','wiperAngle','landingDeck','yawRate']:[]),...(hasFlight?[...flightNavigationOutputs,...flightWakeOutputs,...droneContactOutputs,'drone.rotorSpeed','drone.islandPad','drone.onCarrier','drone.landingState','drone.landingRange','drone.aircraft.bladeCount','drone.vesselDeckWrenches']:[])].filter(name=>!outputs.includes(name))});
 const layout=frame.layout,offsets=new Map(layout.inputs.map(i=>[i.name,i.offset]));
 const controls=new Float64Array(layout.inputs.reduce((n,i)=>n+i.count,0));
 function set(name,value){const i=offsets.get(name);if(i===undefined)throw Error('Unknown world control '+name);
   if(typeof value==='number')controls[i]=value;else controls.set(value,i);}
 if(offsets.has('mainsheetCommand'))set('mainsheetCommand',-1);
 if(offsets.has('jibSheetCommand'))set('jibSheetCommand',3);
 if(offsets.has('idleCamera'))set('idleCamera',1);
 if(offsets.has('stationUp'))set('stationUp',5);
 if(offsets.has('subBallastTrim'))set('subBallastTrim',-1);
 if(offsets.has('autoTabs'))set('autoTabs',1);
 if(offsets.has('sternLiftGoal'))set('sternLiftGoal',1);
 if(offsets.has('omitWake'))set('omitWake',omitWake);
 if(offsets.has('vmgPenaltySide'))set('vmgPenaltySide',1);
 Object.entries(initial).forEach(([name,v])=>set(name,v));
 let tileTime;
 function unpack(fields,values){
   for(const v of fields){
     state.set(v.name,v.shape.length?values.subarray(v.offset,v.offset+v.count):values[v.offset]);
     if(v.name==='boatWater.tile')tileTime=time;
   }
 }
 const wakeGroup=layout.sampled.findIndex(fields=>fields.some(v=>v.name==='waves.height'));
 let wakeRevision=0;
 function receive(f,revision){time=f.time;
   if(f.mapRows)state.set('keyframes',f.mapRows);
   const acceptWake=surveyView.wakeSurface && revision===wakeRevision;
   if(acceptWake&&f.bowHeight)state.set('bowHeight',f.bowHeight);
   if(acceptWake&&f.bowFoam)state.set('bowFoam',f.bowFoam);
   if(acceptWake&&f.bowSpray)state.set('bowSpray',f.bowSpray);
   unpack(layout.outputs,f.values);
   f.sampled?.forEach((values,i)=>{if(values && (i!==wakeGroup || acceptWake))unpack(layout.sampled[i],values);});
 }
 receive(frame,wakeRevision);
 function vesselFrame(){
   let pose=worldRenderPose(state);
   if(!pose){
     const [e,n,u,roll,pitch,yaw]=state.get('boatPose');
     pose={r:[e,n,u],q:enuEulerQuaternion(roll,pitch,yaw)};
   }
   const [east,north]=pose.r,heading=yawOf(pose.q);
   return {...pose,heading,surface:waterFrame([east,north,heading])};
 }
 function waterFrame([east,north,heading],swell=state.get('swell'),wind=[state.get('wind.localEast'),state.get('wind.localNorth')]){
   const tile=state.get('boatWater.tile');
   const velocity=state.get('bowSpeed'), sections=state.get('bowSources');
   const fields=[state.get('boatWater.gridStamp')??tileTime,state.get('boatWater.tide'),...swell];
   if(velocity&&sections)fields.push(heading,...velocity,...sections);
   const stamp=time;
   return {time:stamp,wind:{x:wind[0],y:wind[1]},
     observe:sampler=>sampler.observe(stamp,east,north,fields,tile,singleBow)};
 }
 // Keep the worker supplied while the main thread draws. Both requests run
 // serially on the same FMU. Step counts here are centiseconds, even when
 // the FMU takes two ticks per communication point.
 let batchSize=5,wallMsPerTick=10,workerMilliseconds=0;
 let outstanding=0,queued=0,afterAdvance,appliedHoistCommand=0,profileRequested=false;
 let epochOrigin;
 const batchStarts=new Set();
 const hoistOffset=offsets.get('subHoist');
 function advance(steps,headroom=false,rate=1){
   if(error)throw error;
   if(document.hidden&&!options.background?.())return 0;
   // Limit the time before fresh helm inputs reach an accelerated worker.
   const batchTicks=Math.min(5*rate,Math.max(5,Math.floor(35/wallMsPerTick)));
   batchSize=headroom?10:Math.ceil(batchTicks/stepTicks)*stepTicks;
   const capacity=Math.max(0,2*batchSize-outstanding-queued);
   const accepted=Math.floor(Math.min(steps,capacity)/stepTicks)*stepTicks;
   queued+=accepted;
   dispatch();
   return accepted;
 }
 function dispatch(){
   while(!error&&pending.size<2&&queued&&(!document.hidden||options.background?.())){
     const steps=Math.min(batchSize,queued);
     queued-=steps;
     set('epoch',epochOrigin??Date.now()/1000-time-.01*outstanding);
     outstanding+=steps;
     const revision=wakeRevision,started=performance.now();
     const hoistCommand=hoistOffset===undefined?0:controls[hoistOffset];
     const batch=profileRequested?{started}:null;
     if(batch)batchStarts.add(batch);
     send({type:'advance',steps,values:controls,surveyView,profile:Boolean(batch)}).then(f=>{
       const arrived=performance.now(),wallMs=arrived-started;
       if(batch)batchStarts.delete(batch);
       appliedHoistCommand=hoistCommand;
       outstanding-=steps;
       // A second queued request also waits for the first one and browser
       // presentation. Only the worker service time predicts the next batch.
       const serviceMs=f.serviceMs??wallMs;
       workerMilliseconds+=serviceMs;
       wallMsPerTick=.8*wallMsPerTick+.2*serviceMs/steps;
       receive(f,revision);
       const endMs=batch?performance.now():arrived;
       const profile=f.profile&&{
         ...f.profile,
         requestMs:Math.max(0,f.profile.startedAt-performance.timeOrigin-started),
         responseMs:Math.max(0,arrived-(f.profile.finishedAt-performance.timeOrigin)),
         unpackMs:endMs-arrived,
       };
       afterAdvance?.(time,wallMs,serviceMs,steps,profile,started,endMs);
       dispatch();
     }).catch(e=>{if(batch)batchStarts.delete(batch);queued=0;fail(e);});
   }
 }
 function view(prefix,write){
   const get=name=>{
     const full=prefix+'.'+name;
     if(!state.has(full))throw Error('Unbound world observation '+full);
     return state.get(full);
   };
   return {get,getMany:names=>names.map(get),has:name=>state.has(prefix+'.'+name),set:write,get time(){return time;}};
 }
 const axes=['forward','left','climb','turn'];
 const flight=view('drone',(n,v)=>{const i=axes.indexOf(n);if(i>=0)controls[offsets.get('flightPilot')+i]=v;
   else if(n==='stationEast'||n==='stationNorth')controls[offsets.get('station')+Number(n==='stationNorth')]=v;
   else set(n==='pilot'?'flightManual':n,v);});
 async function seedFlight(start,environment={}){
   const [east,north,altitude]=start.position;
   const initial=[...Object.entries(environment),['station[1]',east],['station[2]',north],['stationUp',altitude]];
   const started=await send({type:'seedFlight',parameters:flightStartParameters(start),initial,surveyView});
   receive(started,wakeRevision);
   for(const [name,value] of Object.entries(environment))set(name,value);
   set('station',[east,north]);
   set('stationUp',altitude);
 }
 return {modelName:layout.modelName,advance,seedFlight,stepTicks,setEpochOrigin(value){epochOrigin=value;},get workerMilliseconds(){return workerMilliseconds;},get appliedHoistCommand(){return appliedHoistCommand;},get queuedSteps(){return queued;},get scheduledSteps(){return outstanding+queued;},setAfterAdvance(callback){afterAdvance=callback;},
 setPerformanceProfiling(enabled){profileRequested=enabled;},
 get oldestProfiledBatch(){return batchStarts.values().next().value?.started;},
 setLoadInspection(enabled){surveyView.loads=enabled;},setPhysicsRequested(enabled){surveyView.physics=enabled;},setRigContactRequested(enabled){surveyView.rigContacts=enabled;},setWakeSourceRequested(enabled){
   surveyView.wakeSource=enabled;
   if(!enabled)state.delete('waves.sourceStrips');
  },setWakeEnabled(enabled){
   if(offsets.has('omitWake'))set('omitWake',Number(!enabled));
   if(surveyView.wakeSurface!==enabled)wakeRevision++;
   surveyView.wakeSurface=enabled;
   if(!enabled)for(const name of ['waves.height','bowHeight','bowFoam','bowSpray','bowSpeed','bowSources','bowFrame','sternFoamTrail'])state.delete(name);
 },hasSubBallastTrim:offsets.has('subBallastTrim'),hasSubFlood:offsets.has('subFlood')&&state.has('subFloodState'),hasPeerCruisers:offsets.has('peerCruisers'),hasPeerLiftStates:offsets.has('peerLiftStates'),hasPeerSubs:offsets.has('peerSubs'),hasWiper:offsets.has('wiperSwitch'),hasAnchor:offsets.has('lowerAnchor'),hasLandingLoad:offsets.has('droneLandingLoad'),hasSternLift:offsets.has('sternLiftGoal')&&offsets.has('sternLiftOccupied')&&state.has('sternLiftState'),hasVesselDecks:offsets.has('vesselDecks'),hasEncounter:offsets.has('startEncounter')&&offsets.has('encounterTargets')&&state.has('encounterShark'),hasSubHoist:offsets.has('subHoist'),hasSubHoistUp:offsets.has('subHoistUp'),hasHoistHandoff:offsets.has('subHoistQuaternion')&&offsets.has('subHoistAngularVelocity'),hasSubMode:offsets.has('subMode')&&offsets.has('subAttitudePilot'),hasAnimalTraffic:offsets.has('animalTraffic'),hasAnimalJoints:offsets.has('animalJoints'),hasSwimmerWater:offsets.has('swimmerWater'),hasAnimals:offsets.has('animals'),hasSeaClock:offsets.has('seaClockOffset'),hasWindAnchor:offsets.has('windAnchor'),hasPeerWake:offsets.has('peerWake'),hasRotorWake:offsets.has('rotorWakeTraffic'),hasDroneContact:offsets.has('droneTraffic'),setSurveyView(acquireSurvey,showSonar,map,dvl=false){
   surveyView.dvl=showSonar||dvl;surveyView.camera=showSonar;surveyView.map=map;
   const separateSonar=offsets.has('imagingSonar');
   if(separateSonar)set('imagingSonar',Number(showSonar));
   if(offsets.has('idleCamera'))set('idleCamera',acquireSurvey||(!separateSonar&&showSonar)?-1:1);
 },clearQueued:()=>{queued=0;},set,hasControl:name=>offsets.has(name),flight:hasFlight?flight:null,boat:hasBoat?view('boat',(n,v)=>set(n==='sailVortexLattice'||rigInputs.includes(n)?n:boatInputs[n],v)):null,race:view('race'),wind:view('wind'),
   vesselFrame,waterFrame,get:name=>state.get(name),has:name=>state.has(name),get time(){return time;}};
}
