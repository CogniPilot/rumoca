import assert from 'node:assert/strict';
import test from 'node:test';
import * as T from '../viewer/vendor/three.module.mjs';
import {wildlifeWater} from '../viewer/wildlife-wake.mjs';
import {
  trampWeave, trampPanel, trampSheetCoordinate, trampSheetWindow, trampTailPoint
} from '../viewer/generated/earth-materials.mjs';
import {forwardTravelerSeat, keepFallsAboveTrampoline, settleMainFalls} from '../viewer/board/trampoline.mjs';
import {routeMastSheet} from '../viewer/board/mast-sheet-route.mjs';
import {boatFields,observeBoat} from '../viewer/board/boat.mjs';
import {hoistCapture,hoistTravel,piccardFlood} from '../viewer/generated/scene-projections.mjs';
import {piccardParts,piccardWireframe,viewport} from '../viewer/piccard-geometry.mjs';
import {applyRiderPose,measuredPoseInCarrier} from '../viewer/piccard-hoist.mjs';
import {liftMechanism,liftPose} from '../viewer/stern-lift.mjs';
import {forEachGridEdge} from '../viewer/physics-geometry.mjs';
import {
  battenTexturePaths,clothTopology,readSailPanels,sailPanelTexture,sailTelltalePockets,sailTopology
} from '../viewer/board/sail-battens.mjs';
import {forEachSection} from '../viewer/hull-sections.mjs';
import {attachHobieBattenTips} from '../viewer/board/hobie-batten-tips.mjs';
import {sailRibbonEdge,sailRibbonHinge,sailSleeve} from '../viewer/generated/scene-projections.mjs';
import {pierSolids, pierPosts, pierHeight, landingMotion} from '../viewer/ocean-pier.mjs';
import {bowSheet} from '../viewer/bow-sheet.mjs';
import {compartmentWater} from '../viewer/compartment-water.mjs';
import {displacementFlow, planingSpray, pontoonSpray} from '../viewer/planing-spray.mjs';
import {emitReentrySpray} from '../viewer/water-spray.mjs';
import {
  spraySection,sprayInterval,parcelBudget,sectionDrop,shoulderDrop,hullInterval,sprayBatch,portTarget,portView,
  sceneAttitude,hullProbe,wetChine,impactDrop,planingDrop,pontoonJet,pontoonDrop
} from '../viewer/generated/scene-projections.mjs';
import {waveEntries} from '../viewer/wave-entries.mjs';
import {
  compassReading, compassWaypoint, readRace, raceCaption, raceClock, raceGroundTrack, seaCode, significantHeight
} from '../viewer/compass.mjs';
import {
  attachShaftRecord, bowGaugeComparison, createWakePlayback, readHeadSeaTrial, sampleTrial
} from '../viewer/onrt-trial.mjs';
import {elevation,bowGaugeElevation,waveCutCsv,period,wakeStep,vesselStep} from '../viewer/onrt-basin.mjs';
import {createWakeDisplayGrid,createDeckHeightMap} from '../viewer/onrt-wake-display.mjs';
import {controlledRace, fleetFinishes, lapClock, rollingFeedingScore} from '../viewer/lap-board.mjs';
import {BasinAdvance, BasinDrive, TurnGuide, TurnCrossing, TrainReadout,
  DialWind, DialFace, DialMark, SeaHeight} from '../viewer/gui-charts.mjs';
import {basinHeightCode,basinOrbit,basinPreset} from '../viewer/generated/scene-projections.mjs';

test('swimmer inspection follows both reused solver buffers and the cruiser samples its actual strips', async () => {
  let height=0.1;
  const solver={
    set(){},advance(){},getMany:()=>[[0,0],1],
    get(name,field){
      assert.equal(name,'field');
      field.fill(0);
      field.fill(height,0,field.length/3);
    }
  };
  const water=wildlifeWater(T,{},async()=>solver);
  const sample=time=>water.sample(0,time,new Float64Array(60),new Float64Array(5),'a',1);
  sample(0);
  await new Promise(resolve=>setImmediate(resolve));
  sample(0);
  sample(0.1);
  assert.equal(water.inspection('whale','a').values[0],height);
  water.clear();
  assert.equal(water.inspection('whale','a'),null);
  assert.equal(water.elevation(0,0),0);
  for(const time of [1,1.1]){
    height=time===1?0.25:0.375;
    sample(time);
    const grid=water.inspection('whale','a');
    assert.equal(grid.values[0],height);
    assert.equal(grid.heightAt(0,0),height);
  }
  const stripEast=new Float64Array(12).fill(50),stripNorth=new Float64Array(12);
  stripEast[7]=0;
  const loads=water.hullWater(0,0,0,{stripEast,stripNorth});
  assert.deepEqual([...loads],[0,0,0,0,0,0,0,height,0,0,0,0,height,0,0]);
});

test('open weave alternates yarns and the two trampoline panels meet the bowed traveler', () => {
  assert.deepEqual(trampWeave(0,0),{red:39,green:40,blue:43,alpha:0,bump:128});
  assert.deepEqual(trampWeave(3,3),{red:47,green:48,blue:51,alpha:247,bump:165});
  assert.deepEqual(trampWeave(11,3),{red:51,green:52,blue:55,alpha:247,bump:165});
  for(const v of [0,.25,1]){
    const left=trampPanel(1,v,1,0,0),right=trampPanel(1,1-v,-1,0,0);
    assert.ok(Math.abs(left.y+right.y)<1e-12);
    assert.ok(Math.abs(left.z-right.z)<1e-12);
    assert.ok(Math.abs(forwardTravelerSeat(left.y).x-left.x-.049)<1e-12);
  }
});

test('sheet interpolation pins both sheaves and preserves slack at the weighted midpoint', () => {
  const knots=[0,.3,1];
  for(const main of [0,1])for(const [i,expected] of [[0,.1],[12,.5],[24,1.3]]){
    const w=trampSheetWindow(i,25,knots.length,main);
    assert.equal(w.parabolic,main);
    const {value}=trampSheetCoordinate(.1,1.3,knots[2],2,w.low,w.u,w.fraction,w.parabolic,
      knots[w.prior],knots[w.low],knots[w.low+1],knots[w.after],knots[1]);
    assert.ok(Math.abs(value-expected)<1e-12);
  }
  for(const i of [0,16,32]){
    const p=trampTailPoint(i,32,.45,.035);
    assert.ok(Math.abs(p.startWeight+p.endWeight-1)<1e-12);
    assert.ok(Math.abs(p.rise-(i===16?.035:0))<1e-12);
  }
});

test('the jib sheet wraps a raked mast on the prior side and pins both measured ends', () => {
  const stations=[.1,0,.5, .2,0,1, .4,0,2];
  const from={x:-.84,y:0,z:.8},to={x:1.4,y:0,z:2};
  const points=new Float64Array(51);
  for(const prior of [0,-1,1]){
    const side=routeMastSheet(from,to,.12,stations,.085,points,prior);
    assert.equal(side,prior||1);
    assert.deepEqual([...points.slice(0,3)],[-.84,0,.8]);
    assert.deepEqual([...points.slice(-3)],[1.4,0,2]);
    for(let i=0;i<points.length;i+=3){
      assert(Math.hypot(points[i]-.2*points[i+2],points[i+1])>=.085-1e-12);
    }
    assert(Math.abs(points[25]+side*.085)<1e-12);
    assert(Math.abs(points[26]-1.28)<1e-12);
  }
  const saved=points.slice();
  for(const offset of [{y:1},{z:.45}]){
    assert.equal(routeMastSheet({...from,...offset},{...to,...offset},0,stations,.085,points,1),0);
  }
  assert.equal(routeMastSheet(from,from,.1,undefined,.085,points),0);
  assert.equal(routeMastSheet(from,to,.1,stations.slice(0,3),.085,points),0);
  assert.deepEqual(points,saved);
});

test('main and jib pockets trace the cut cloth and tape anchors stay on their triangles', () => {
  const rows=[0,.2,.4,.6,.8,1];
  const {uv,pockets}=sailPanelTexture(rows,rows);
  assert.equal(pockets.length,4);
  assert.equal(clothTopology.length,90);
  assert.equal(sailTopology(19).length,324);
  for(const sail of [0,1]){
    const paths=battenTexturePaths(sail);
    assert.deepEqual(paths.map(line=>line.length),sail?[7,7,7,7]:[7,6,7,6,7,7,7,7]);
    assert(Math.abs(paths[0][0][1]-(sail?.88:.91))<1e-12);
    assert(Math.abs(paths.at(-1).at(-1)[1]-(sail?.27:.114))<1e-12);
    const windows=sailTelltalePockets(sail,null,uv,clothTopology,[1,3]);
    assert.deepEqual(windows.map(w=>[w.outline.length,w.seam.length]),sail?[[19,111],[23,115]]:[[17,109],[17,109]]);
    for(const window of windows)for(const anchor of window.anchors){
      const [a,b,c]=anchor.slice(3);
      assert(Math.min(a,b,c)>=0 && Math.abs(a+b+c-1)<1e-12);
    }
  }
});

test('batten caps follow fractional leech stations and hide on a collapsed chord',()=>{
  const cloth=new T.Float32BufferAttribute(new Float32Array(3*4*3),3),pivot=new T.Group();
  for(let i=0;i<3;i++){
    cloth.setXYZ(4*i+2,0,0,i);
    cloth.setXYZ(4*i+3,1,0,i);
  }
  const update=attachHobieBattenTips(T,pivot,cloth,[1.25],false);
  attachHobieBattenTips(T,pivot,cloth,[1.25],true);
  const [main,jib]=pivot.children.map(tip=>tip.children[1].geometry.parameters);
  assert.equal(main.shapes.holes.length,2);
  assert.equal(jib.shapes.holes.length,1);
  assert.ok(main.options.depth>jib.options.depth);
  const cap=pivot.children[0];
  update();
  assert.deepEqual(cap.position.toArray(),[1,0,1.25]);
  assert.ok(new T.Vector3(0,1,0).applyQuaternion(cap.quaternion).distanceTo(new T.Vector3(1,0,0))<1e-12);
  cloth.setXYZ(6,1,0,1);cloth.setXYZ(10,1,0,2);
  update();
  assert.equal(cap.visible,false);
  cloth.setXYZ(10,1,-1,2);
  update();
  assert.equal(cap.visible,true);
  assert.ok(new T.Vector3(0,1,0).applyQuaternion(cap.quaternion).distanceTo(new T.Vector3(0,1,0))<1e-12);
});

test('sleeve repeats cross seams without a phase jump and telltales taper at the pad',()=>{
  for(const jib of [0,1]){
    const band=sailSleeve(jib,.8,1024,2048,2/3,.6,1,.8);
    assert.ok(Math.abs(band.band*(jib?4.40:7.36)/2048-.105)<1e-12);
    assert.ok(Math.abs(band.shear*band.length-2048*.2)<1e-12);
    const phase=(band.x+band.start)/band.tile;
    assert.ok(Math.abs(phase-Math.round(phase))<1e-12);
  }
  for(const [i,width] of [.00264,.0055,.0055].entries()){
    const h=sailRibbonHinge(i);
    const edge=sailRibbonEdge(0,0,0,h.prior,0,0,h.following,0,0,0,1,0,h.halfWidth);
    assert.ok(Math.abs(edge.z0+width)<1e-12&&Math.abs(edge.z1-width)<1e-12);
  }
});

test('rig and legacy sail panel outputs both override the reference pattern', () => {
  for(const names of [['mainSail','jibSail'],['cloth[1]','cloth[2]']]){
    const samples=new Map();
    for(const name of names){
      for(const [field,value] of Object.entries({rowLuff:[0,.2,1],rowLeech:[0,.28,1],
        telltalePanelRows:[1,2,3],vertex:[],mesh:[name]}))samples.set(name+'.'+field,value);
    }
    const rows=readSailPanels({has:k=>samples.has(k),get:k=>samples.get(k),getMany:keys=>keys.map(k=>samples.get(k))});
    assert.deepEqual(rows.map(row=>row.pattern[0]),names);
    assert.deepEqual(rows.map(row=>row.telltaleRows),[[0,1,2],[0,1]]);
  }
});

test('slack falls clear the deck and rails with continuous curvature and pinned ends', () => {
  const points=new Float64Array(75);
  for(let i=0;i<25;i++){
    const u=i/24;
    points.set([-1.4+u,1.3*u,.55+.38*u-1.68*u*(1-u)],3*i);
  }
  const original=points.slice();
  keepFallsAboveTrampoline(points,25,.005,true);
  assert.deepEqual(points.slice(0,3),original.slice(0,3));
  assert.deepEqual(points.slice(-3),original.slice(-3));
  assert.ok(points[38]>original[38]);
  const curvature=points[2]-2*points[5]+points[8];
  for(let i=5;i<74;i+=3){
    assert.ok(Math.abs(points[i-3]-2*points[i]+points[i+3]-curvature)<1e-12);
    if(points[i-1]<.99)assert.ok(points[i]>=.43-1e-12);
    if(points[i-1]>=.977&&points[i-1]<=1.075)assert.ok(points[i]>=.451-1e-12);
  }
});

test('a fully eased fall can bend over the side rail without a suspended hump', () => {
  const points=new Float64Array(75);
  for(let i=0;i<25;i++){
    const u=i/24;
    points.set([-.8,1.5*u,.55-.6*u+u*u],3*i);
  }
  points[38]=.62;
  const original=points.slice();
  settleMainFalls(points,25,.005);
  assert.deepEqual(points.slice(0,3),original.slice(0,3));
  assert.deepEqual(points.slice(-3),original.slice(-3));
  assert.ok(points[38]<.51);
  for(let i=0;i<=16;i++)assert.ok(points[i*3+2]>=.43-1e-9);
  for(const y of [.977,1.075]){
    const i=Math.floor(y*16),f=y*16-i;
    assert.ok(points[3*i+2]*(1-f)+points[3*i+5]*f>=.451-1e-9);
  }
  assert.deepEqual(points.slice(-12),original.slice(-12));
});

test('sea state excludes mean water level and adds independent swell variance', () => {
  assert.equal(significantHeight([3,3],0),0);
  assert.equal(significantHeight([2,4],2),4*Math.sqrt(3));
  assert.equal(seaCode(significantHeight([0,0],1.7)),6);
  [0,.1,.5,1.25,2.5,4,6,9,14].forEach((limit,i)=>{
    assert.equal(seaCode(limit),i);
    assert.equal(seaCode(limit+.0001),i+1);
  });
  assert.equal(seaCode(NaN),undefined);
  assert.equal(seaCode(-1),undefined);
  assert.equal(significantHeight([],0),undefined);
  const wave=SeaHeight({samples:2,total:6,squares:20,amplitude:2,waveEast:3,waveNorth:4});
  assert.equal(wave.height,4*Math.sqrt(3));
  assert.equal(wave.wavelength,2*Math.PI/5);
  assert.equal(wave.crestToTrough,4);
  assert.equal(wave.hasSwell,1);
});

test('sailing dial rotates true card under the bow and only letters north on the miniature', () => {
  const {radius,rotation}=DialFace({heading:Math.PI/2,sector:0,selectedFrom:0,noGo:.5,targetAngle:.18,small:0,canvasWidth:548});
  const mark=(tick,small=0)=>DialMark({radius,rotation,tick,small,detailed:1});
  assert.equal(mark(0).y0,-38);
  assert.equal(mark(9).cardinal,2);
  assert.equal(mark(9).textX,24);
  assert.equal(mark(9,1).letter,0);
  assert.equal(mark(0,1).letter,1);
  assert.equal(mark(1,1).visible,0);
  assert.equal(mark(3,1).visible,1);
  const east=DialMark({radius,rotation:Math.PI/2,tick:9,small:0,detailed:0});
  assert.equal(east.textY,-24);
});

test('sailing telemetry distinguishes calm, port and starboard and suppresses a coincident mark', () => {
  const readout=[30,.01,1,2,-.8,0,-1,-1,1],navigation=[.009,1,42];
  const model={set(){},get:name=>({readout,navigation})[name]};
  const reading=compassReading(model,{heading:.3});
  assert.equal(reading.sector,null);
  assert.equal(reading.apparentFrom,-.8);
  const direction=angle=>DialWind({speed:2,angle}).direction;
  assert.deepEqual([0,Math.PI,-.8,.8].map(direction),[1,2,3,4]);
  const mark=()=>compassWaypoint(model,[0,0],{x:1,y:1,label:'Buoy'});
  assert.equal(mark(),null);
  navigation[0]=18.5;
  assert.equal(mark().metres,19);
  assert.equal(mark().bearing,'042°T');
});

test('IIHR records rotate starboard and down, align independent shaft timestamps and resample the gauge',()=>{
  const trial=readHeadSeaTrial(['CASE3.12','Rud[deg]','EFD(IIHR)',
    '0 0 1 1 0 0 0 1 1 1 0 0 0 5 0','1 2 1 1 0 0 0 1 1 1 0 0 0 -5 1'].join('\n'));
  const [start,end]=trial.rows;
  assert.equal(start.north,-3.147);
  assert.equal(start.heave,-.03147);
  assert.equal(start.sway,-1.11);
  assert.equal(trial.initial.shaftDemand,538);
  assert.equal(trial.initial.waveDirection,Math.PI);
  assert.equal(sampleTrial(trial.rows,-.1)('helm'),-5);
  assert.equal(sampleTrial(trial.rows,trial.end/2)('helm'),0);
  assert.equal(sampleTrial(trial.rows,trial.end+1)('helm'),5);
  const shafts=stamp=>['1.1-2_EFD','n<sub>2</sub> [rps]','EFD (mean)',
    '0 0 0 0 0 10 20',stamp+' 0 0 0 0 20 30'].join('\n');
  assert.throws(()=>attachShaftRecord(trial,shafts(1.001)),/out of sync/);
  attachShaftRecord(trial,shafts(1.000001));
  assert.equal(start.portAngle,0);
  assert.equal(end.portRpm,1200);
  assert.ok(Math.abs(end.starboardAngle-trial.end*50*Math.PI)<1e-10);
  const gauge=bowGaugeComparison(trial.rows);
  gauge.append({time:0,bowGauge:0});
  gauge.append({time:trial.end*2,bowGauge:4});
  assert.equal(gauge.samples[1].value,2);
  assert.ok(Math.abs(gauge.samples[1].rmse-1.147/Math.sqrt(2))<1e-12);
});

test('IIHR port turn measures the interpolated midship crossing only once',()=>{
  const guide=TurnGuide({});
  const {initialNorth,markEast,markNorth,startEast}=guide;
  const sample={lastHeading:0,lastEast:0,lastNorth:initialNorth,heading:Math.PI,east:2*markEast,
    north:initialNorth+2*(markNorth-startEast-initialNorth),halfTurn:0};
  const hit=TurnCrossing(sample);
  assert.equal(hit.crossed,1);
  assert.ok(Math.abs(hit.advance-2.35)<1e-12);
  assert.ok(Math.abs(hit.transfer-1.32)<1e-12);
  assert.equal(TurnCrossing({...sample,lastHeading:Math.PI/2}).crossed,0);
  assert.equal(TurnCrossing({...sample,halfTurn:1}).crossed,1);
  const drive=BasinDrive({turning:1,towing:0,shaft:0,rudder:0,speed:1,calm:0,degrees:135,startSeconds:2});
  assert.equal(drive.helm,35);
  assert.equal(drive.shaftDemand,guide.initialRpm);
  assert.equal(drive.waveAmplitude,0);
});

test('IIHR wake caps delayed batches and lets a wave train outlive its drive',()=>{
  const frame={elapsed:.5,prior:.1,ready:1,busy:1,replay:0,seconds:0,stopSeconds:0};
  const waiting=BasinAdvance(frame);
  assert.equal(waiting.dt,.15);
  assert.equal(waiting.steps,0);
  assert.equal(waiting.remainder,.16);
  const next={...frame,busy:0,elapsed:0,prior:waiting.remainder};
  const catchup=BasinAdvance(next);
  assert.deepEqual([catchup.steps,catchup.shaftDelta,catchup.helmDelta],[4,22,6]);
  assert.equal(BasinAdvance({...next,replay:1}).steps,0);
  const train={seconds:10,startSeconds:2,stopSeconds:1e9,trainDuration:15,driveDuration:8,
    plungerTravel:.005,heading:Math.PI};
  const {active,driving,remaining,bearing}=TrainReadout(train);
  assert.deepEqual([active,driving,remaining,bearing],[1,0,7,270]);
  assert.equal(TrainReadout({...train,seconds:17}).active,0);
});

test('IIHR height codec and cameras respect the deck and submerged propellers',()=>{
  assert.deepEqual([-.5,0,.5].map(h=>basinHeightCode(h,.5)),[
    {high:0,low:0},{high:127,low:255},{high:255,low:254}]);
  assert.equal(basinPreset(1,0,0,0,579).radius,5.9);
  assert.equal(basinPreset(1,0,0,0,580).radius,4.7);
  const follow=basinOrbit(1,0,0,1,0,0,45,0,0,0,2,0,4,0,0,0,0,0);
  assert.deepEqual([follow.targetX,follow.eyeX,follow.eyeY],[3,34.05,1.95]);
  assert.ok(basinOrbit(0,1,0,0,2.83,-.24,.62,0,0,0,0,0,0,0,0,-1,0,0).eyeY<0);
});

test('IIHR gauges wrap the native grid and omit the damped ends of both port cuts',()=>{
  const tile=Float32Array.of(0,1,2,3);
  assert.equal(wakeStep,4*vesselStep);
  assert.equal(elevation(tile,-period/4,period/4),1.5);
  assert.equal(elevation(tile,period*2,-period/2),2);
  const state={east:0,north:0,pitch:0,roll:0,heading:Math.PI/2,waveNumber:1,waveOmega:2,time:0,surge:1.11,rpm:538};
  const wave={waveDirection:Math.PI,waveAmplitude:.03,initialPhase:.1};
  assert.ok(Math.abs(bowGaugeElevation(state,tile,wave)-elevation(tile,.1,1.625)-.03)<1e-12);
  const rows=waveCutCsv(state,tile).trim().split('\n').slice(1);
  assert.equal(rows.length,322);
  assert.equal(rows[0].split(',')[4],'0.49');
  assert.equal(rows[161].split(',')[4],'1.14');
  assert.ok(rows[0].endsWith(',1')&&rows[160].endsWith(',,0')&&rows[321].endsWith(',,0'));
});

test('the translating wake preserves the mean and compensates for the cubic display filter',()=>{
  const size=8,project=createWakeDisplayGrid(size,period);
  const tile=Float32Array.from({length:size*size},(_,i)=>3+Math.cos(i*Math.PI/2));
  const shifted=project(tile,-period/16,period/8);
  const repeated=project(tile,period*15/16,-period*7/8);
  for(let i=0;i<tile.length;i++){
    const expected=3+1.5*Math.cos((i-.5)*Math.PI/2);
    assert.ok(Math.abs(shifted[i]-expected)<1e-6&&Math.abs(repeated[i]-expected)<1e-6);
  }
});

test('the deck survey retains the upper horizontal surface and ignores vertical panels',()=>{
  const hull=new T.BufferGeometry();
  hull.setAttribute('position',new T.Float32BufferAttribute([
    -1,2,0,1,2,0,-1,2,1, -1,1,0,-1,1,1,1,1,0, -1,0,0,1,0,0,-1,4,0
  ],3));
  const {texture,scale,uv}=createDeckHeightMap(T,hull);
  assert.deepEqual(uv.toArray(),[-1,0,.5,1]);
  assert.equal(scale,4);
  assert.equal(texture.image.data[0],128);
  assert.equal(texture.image.data.at(-1),0);
  texture.dispose();
  hull.dispose();
});

test('the basin playback clock buffers three wake steps, retains adjacent frames and holds at trial end',()=>{
  const stream=createWakePlayback(.1);
  const rows=Array.from({length:6},(_,i)=>({state:{time:i/10}}));
  assert.equal(stream.sample(.01),undefined);
  stream.append(rows.slice(0,3));
  assert.equal(stream.sample(.1).mix,0);
  stream.append(rows.slice(3,4));
  assert.ok(Math.abs(stream.sample(.05).mix-.5)<1e-12);
  stream.append(rows.slice(4));
  const {left,right,mix}=stream.sample(1,.35);
  assert.equal(left,rows[3]);
  assert.equal(right,rows[4]);
  assert.ok(Math.abs(mix-.5)<1e-12);
});

test('finish proposals wait for peers and preserve reviewed names and exact clock boundaries',()=>{
  const results=fleetFinishes(),events=[];
  results.propose(100,120,'z','Captain Alma',1);
  results.propose(100,118,'a','Captain Linh 1234567890123456',1.2);
  results.settle(1.99,1,(...args)=>events.push(args));
  assert.equal(events.length,0);
  results.settle(2,1,(...args)=>events.push(args));
  assert.deepEqual(events,[[100,118,'Captain Linh 1234567890123456']]);
  assert.equal(results.accept(200,3800,'Player'),false);
  assert.equal(results.accept(200,200,'Player'),false);
  assert.equal(results.accept(200,203,'Captain Unknown 1234567890123456'),false);
  assert.equal(results.accept(200,203,'Player'),true);
  assert.equal(lapClock(599),'0:59.9');
  assert.equal(lapClock(600),'1:00.0');
});

test('the feeding window expires at five minutes and clears across authority resets',()=>{
  const score=rollingFeedingScore(),sample=(time,total)=>score.sample(time,total,true);
  sample(0,10);
  sample(1,14);
  assert.equal(sample(300,16).count,6);
  assert.deepEqual(sample(301,16),{count:2,best:6,improved:false});
  assert.equal(sample(302,1).best,0);
  assert.equal(sample(303,2).best,1);
  assert.equal(sample(302,2).best,0);
});

test('a race model advances only on a continuous seat and bounded clock',async()=>{
  const steps=[],closed=[];
  const race=controlledRace(async()=>({advance:dt=>steps.push(dt),set(){},close:()=>closed.push(true)}));
  const sample=(time,east=0,trace=time)=>race.sample('a',[east,0],time,10,0,()=>[],trace);
  sample(0);
  await Promise.resolve();
  sample(.048);
  sample(.049);
  sample(.5);
  assert.deepEqual(steps,[.049,.1]);
  sample(.6,60);
  await Promise.resolve();
  sample(.7,60,.4);
  assert.equal(closed.length,2);
  assert.deepEqual(steps,[.049,.1]);
});

test('race clock wraps once, keeps the active heat and shows the ordered course cues', () => {
  const data={countdown:299.2,stage:2,heatStart:100,elapsed:65.7,lapTime:65.79};
  const scorer={has:key=>key in data,get:key=>data[key]};
  const sample=previous=>readRace({race:scorer,scorer,start:0,utc:165.7,previous});
  const row=sample(2);
  assert.equal(row.horn,1);
  assert.equal(sample(null).horn,0);
  assert.equal(sample(row.left).horn,0);
  assert.equal(row.label,'START');
  assert.equal(row.tenths,658);
  assert.equal(row.timing.phase,'Leg 1/3 · Race 1:05');
  assert.equal(row.timing.compact,'Next 5:00');
  assert.equal(raceCaption(row,{label:'Gate',bearing:'042°T',metres:19},true,'1:05.8').status,
    'Gate · 042°T · 19 m · Lap 1:05.8');
  assert.equal(raceClock(0,59.1,0,-1,true).phase,'Return behind line');
  assert.equal(raceClock(0,59.1,0,-1,true).next,'Starts in 1:00');
  assert.equal(raceClock(1,12,0,13,true).phase,'Over early · Race 0:13');
  assert.equal(raceClock(5,12,72,145).phase,'Finished · 1:12');
});

test('ground track uses a fresh interval and resets across a rewind or a change of racer', () => {
  const input=[];
  const track=raceGroundTrack({set:(name,v)=>input.push([name,v]),get:()=>3});
  assert.equal(track('a',[1,2,3],7),undefined);
  assert.equal(track('a',[3,4,5],7),undefined);
  assert.equal(track('a',[3,4,5],9,[.1,.2,.3]),3);
  assert.deepEqual(input,[['track',[1,2,3,3,4,5,2,.1,.2,.3]]]);
  assert.equal(track('a',[1,2],7),undefined);
  assert.equal(track('b',[1,2],8),undefined);
  assert.equal(track('b',null,10),undefined);
  assert.equal(input.length,1);
});

test('the fixed landing and eight piles agree with the sampled seabed', () => {
  const ground=(x,y)=>-x/y,posts=pierPosts(ground),solids=pierSolids(ground);
  assert.equal(posts.length,8);
  assert.equal(solids.length,9);
  posts.forEach(([x,y,z,,,h],i)=>{
    assert.ok(Math.abs(z-h-ground(x,y)+.35)<1e-10);
    assert.equal(solids[i+1][2],z+h);
  });
});

test('the hinged gangway follows the heave output and slides on the pontoon', () => {
  const update=landingMotion();
  for(const deck of [-1.35,.54,1.6,3.32]){
    const level=update(1,[deck,0]);
    const toe=25.46-Math.sqrt(6.45**2-(level-.84)**2);
    assert.ok(toe>17.6&&toe<19.7);
    const slope=[0,0];
    assert.ok(Math.abs(pierHeight(toe,level)-deck)<1e-9);
    assert.equal(pierHeight(25.46,level),.84);
    assert.ok(Math.abs(pierHeight((25.46+toe)/2,level,slope)-(deck+.84)/2)<1e-9);
    assert.ok(Math.abs(slope[1]-(.84-deck)/(25.46-toe))<1e-9);
  }
  const preview=landingMotion();
  assert.equal(preview(0,null,()=>0),.54);
  let z;
  for(let i=1;i<=120;i++)z=preview(i/60,null,()=>1);
  assert.ok(Math.abs(z-1.54)<.01);
});

test('preview samples the three landing stations once per advancing frame and resumes from the solver', () => {
  const update=landingMotion(),samples=[];
  const water=(east,north)=>{samples.push([east,north]);return east-39;};
  assert.equal(update(0,[.84,.4]),.84);
  assert.ok(Math.abs(update(.01,null,water)-.84521624)<1e-12);
  assert.deepEqual(samples,[[37.5,18.65],[40,18.65],[42.5,18.65]]);
  assert.ok(Math.abs(update(.137,null,water)-.982502972474117)<1e-12);
  assert.equal(samples.length,6);
  assert.ok(Math.abs(update(.137,null)-.982502972474117)<1e-12);
  assert.equal(update(.137,[1.07,-.3]),1.07);
  assert.equal(update(.137,null),1.07);
});

test('landing follows the soft guides but resets to the clamped waterline after a seek', () => {
  const update=landingMotion();
  assert.equal(update(0,[3.7,.9]),3.7);
  assert.ok(Math.abs(update(.01,null,()=>10)-3.70151976)<1e-12);
  assert.equal(update(.51,null,()=>10),3.32);
  assert.equal(update(0,null,()=>-10),-1.35);
  assert.equal(update(0,[-2,-1]),-2);
  assert.ok(Math.abs(update(.01,null,()=>-10)+1.9975622)<1e-12);
  assert.equal(update(12,null,()=>0),.54);
  assert.equal(update(12.01,null,()=>0),.54);
});

test('the sailing observation packet preserves the pose, integer states and both cloth sections', () => {
  const vertices=Array.from({length:144},(_,i)=>i);
  const rig=[vertices,[1,2],[3,4],[5,6],[7,8],[11,12],[13,14],15,16];
  const packet=observeBoat({
    getMany:keys=>[...rig,...keys.slice(rig.length)],
    get:k=>k==='leg'?2:-1,
  });
  assert.equal(boatFields.length,30);
  assert.deepEqual(packet.slice(0,11),['east','north','heading','heave','heel','pitch','sheet','rudder',2,-1,16]);
  assert.deepEqual(packet.slice(11,21),[7,19,31,43,55,79,91,103,115,127]);
  assert.deepEqual(packet.slice(21,29),[1,3,2,4,5,7,6,8]);
  assert.deepEqual(packet.slice(-149),[...vertices,11,12,13,14,15]);
});

test('the Piccard housing and pickup face share the collision solids with independently mounted ducts', () => {
  const nominal=piccardParts();
  assert.equal(nominal.parts.length,13);
  assert.deepEqual(viewport,{center:[.27,0,.05],radius:.084});
  const lines=piccardWireframe(nominal);
  assert.equal(lines.length,(7*28+6*12)*6);
  assert.deepEqual(lines.slice(0,3),[-.271,.0915,.05]);
  const moved=piccardParts([[.1,.2,.3]],[[0,0,1]]);
  assert.deepEqual(moved.parts[1].half,[.053,.053,.02375]);
  assert.deepEqual(moved.parts[1].center,[.1,.2,.3+.00025]);
  assert.equal(moved.parts[1].axis,2);
  assert.deepEqual(moved.parts.slice(2),nominal.parts.slice(7));
  assert.equal(nominal.parts[1].axis,0);
});

test('the older Piccard breach response integrates pressure head and applies the captured water weight', () => {
  assert.equal(piccardFlood(.5,-1,10).fraction,.5);
  assert.equal(piccardFlood(.5,4,-1).fraction,.5);
  const half=piccardFlood(0,4,2),whole=piccardFlood(0,4,4);
  assert(Math.abs(whole.fraction-piccardFlood(half.fraction,4,2).fraction)<1e-14);
  assert(Math.abs(whole.mass-3.28*whole.fraction)<1e-12);
  assert(Math.abs(24*whole.heave+9.80665*whole.mass)<1e-12);
  assert(half.fraction>piccardFlood(0,.1,2).fraction);
});

test('the davit stops over the cradle and catches only aligned, inward crossings', () => {
  assert.deepEqual(hoistTravel(.95,1,1),{level:1,rate:0});
  assert.deepEqual(hoistTravel(.5,0,1),{level:.375,rate:-.125});
  const atRail=liftMechanism(0),inboard=liftMechanism(1);
  assert(Math.abs(atRail.padZ+.34)<1e-12&&Math.abs(inboard.padZ-.73325)<1e-12);
  assert(Math.abs(atRail.padY-2.23)<1e-12&&Math.abs(inboard.padY-.13)<1e-12);
  const pose=liftPose({x:0,y:0,z:0,heel:0,pitch:0,yaw:0,yawRate:1},0);
  assert.deepEqual([pose.ve,pose.vn,pose.vu],[-atRail.padY,atRail.padX,0]);
  assert.equal(hoistCapture(-.1,0,.1,.1,0,-.1,1).caught,1);
  assert.equal(hoistCapture(-.1,0,.1,.1,0,-.1,.8).caught,0);
  assert.equal(hoistCapture(-.1,0,-.1,.1,0,.1,1).caught,0);
});

test('rider registration preserves the measured swing and adds the current carrier twist', () => {
  const carrier=new T.Group(),mesh=new T.Group();
  carrier.position.set(1,2,3);
  carrier.rotation.z=Math.PI/2;
  const lift={pose:[10,7,2, 1,0,0, 1,0,0, 0,0,1, 0,0,1.5],
    poseCarrier:[9,7,2, 0,0,0, 1,0,0, 0,0,1]};
  const pose=measuredPoseInCarrier(T,carrier,lift,{ve:4,vn:5,vu:6,we:0,wn:0,wu:2});
  const expected=[1,3,3, 3,5,6, 0,1,0, 0,0,1, 0,0,2.5];
  expected.forEach((value,i)=>assert(Math.abs(pose[i]-value)<1e-12));
  applyRiderPose(T,mesh,pose);
  assert(mesh.quaternion.angleTo(carrier.quaternion)<1e-7);
  assert.equal(measuredPoseInCarrier(T,carrier,lift)[14],1.5);
  assert.equal(measuredPoseInCarrier(T,carrier,{}),undefined);
});

test('diagnostic grids enumerate each interior neighbour once and preserve optional diagonals', () => {
  const edges=[];
  forEachGridEdge(3,2,(a,b,n)=>edges.push([a,b,n]),true);
  assert.deepEqual(edges,[[0,1,0],[0,3,0],[0,4,-1],[1,2,0],[1,4,1],[1,5,-1],[2,5,2],[3,4,1],[4,5,1]]);
});

test('hull diagnostics close each section and keep the pontoons separate', () => {
  for(const [count,ring] of [[12,8],[6,7]]){
    const vertices=Float32Array.from({length:count*ring*3},(_,i)=>i);
    let sections=0,edges=0;
    forEachSection({vertices,ring},()=>{},(x,y,z,next)=>{
      assert.equal(next,3*(sections*ring+(edges+1)%ring));
      edges++;
    },()=>sections++);
    assert.equal(sections,count);
    assert.equal(edges,count*ring);
  }
  const wet=[];
  forEachSection({stations:[0,1,0,.1,.2,.3],fractions:[0,.5,.9,1],separation:1,volume:[.02,.05]},
    v=>wet.push(v),()=>{},()=>{});
  assert.deepEqual(wet,[.02,.05]);
  const edges=[],labels=[];
  const stations=Array.from({length:8},(_,i)=>[i,.5,0,.1,.2,.3]).flat();
  forEachSection({stations,fractions:[0,.5,.9,1],separation:1,volume:Array.from({length:16},(_,i)=>i)},
    ()=>{},(...row)=>edges.push(row),(...row)=>labels.push(row));
  assert.deepEqual(edges[0],[0,1,0,0,.75,.1]);
  assert.deepEqual(edges[6],[0,.5,.3,0,1.5,.3]);
  assert.deepEqual(edges[8*7+6],[0,-1.5,.3,0,-.5,.3]);
  assert.deepEqual(labels[8],[0,-.5,.3,8]);
  assert.equal(labels[9][3],undefined);
});

test('steady flux and the entry rate use separate samples on each hull', () => {
  const strips=new Float64Array(36),sources=new Float64Array(84),read=displacementFlow();
  strips[11]=.03;sources[26]=.18;
  assert.deepEqual(read(0,strips,sources)[0],{volume:.03,rate:0,advected:.18});
  strips[29]=.02;
  assert.equal(read(0,strips,sources)[1].volume,0);
  assert.ok(Math.abs(read(.1,strips,sources)[1].rate-.2)<1e-10);
  strips[29]=0;
  assert.equal(read(2,strips,sources)[1].rate,0);
});

test('one ECS impact produces one burst and sound while its wash continues across frames', () => {
  const wash=new T.Vector4(),uniforms={waveWash:{value:[wash]},waveWashCount:{value:0}};
  const drops=[],sounds=[];
  const present=waveEntries(new T.PerspectiveCamera(),{
    audible:true,waterSlap(...args){sounds.push(args);}
  },uniforms,{emit(...args){drops.push(args);},clear(){drops.length=0;},draw(){}});
  const events=[0,0,1,1.8,3,4,0,0,0,1,2,72,0,0];
  const render=time=>present(events,time,.1,[3,-1],true);
  render(1);
  assert.equal(drops.length,112);
  assert.ok(drops.every(row=>row.every(Number.isFinite)));
  assert.deepEqual(sounds,[[5,.6,.1,1.8,'hull']]);
  assert.equal(uniforms.waveWashCount.value,1);
  assert.equal(wash.z,1);
  const first=drops.slice();
  render(1.12);
  assert.ok(wash.z>0&&wash.z<1);
  assert.deepEqual(drops,first);
  assert.equal(sounds.length,1);
  render(1.72);
  assert.equal(uniforms.waveWashCount.value,0);
  render(1);
  assert.deepEqual(drops,first);
  assert.equal(sounds.length,2);
});

test('a reentry turns with the body and keeps the surface level and release time',()=>{
  const rows=[];
  emitReentrySpray({emit(...row){rows.push(row);}},{
    x:5,y:2,z:-.2,time:8,yaw:Math.PI/2,eastSpeed:4,northSpeed:0,downSpeed:14,halfBeam:1,halfLength:2,
  });
  assert.equal(rows.length,96);
  assert.ok(rows.every(row=>row.every(Number.isFinite)&&row[3]===8&&row[8]===-.2));
  assert.ok(Math.abs(rows[0][0]-4.78)<1e-9);
  assert.ok(Math.abs(rows[0][4]-.66)<1e-9);
  assert.ok(rows.every(row=>row[6]<=4.2));
});

test('spray retains fractional volume, clips submerged runoff and resets on discontinuities',()=>{
  assert.equal(sprayInterval(4.01,4,0).sampleNow,0);
  assert.equal(sprayInterval(4.01,4,1).sampleNow,1);
  for(const t of [3,5])assert.deepEqual(sprayInterval(t,4,0),{reset:1,dt:0,sampleNow:1});
  const wet=spraySection(.1,-1,0,.1,0,-3,1,1);
  assert.equal(wet.emerged,-1);
  assert.equal(wet.advance,3);
  assert.equal(spraySection(.1,.1,0,.1,0,3,1,1).emerged,1);
  const part=parcelBudget(0,.25,.00001,0,0,1,1);
  assert.equal(part.count,0);
  assert.equal(parcelBudget(part.carry,.25,.00001,0,0,1,1).count,1);
  assert.equal(hullInterval(4.000001,4,1).reset,1);
  assert.equal(hullInterval(4.000001,4,0).reset,0);
  assert.equal(hullInterval(4.26,4,0).dt,0);
  assert.equal(sprayBatch(5.99,4,1).visible,1);
  assert.equal(sprayBatch(6,4,1).visible,0);
  const drop=z=>sectionDrop(0,0,z,1,0,z,4,.25,1,0,4,2,1,0,1,0,0,0,1,7561);
  assert.equal(drop(-1).visible,0);
  assert.equal(drop(1).visible,1);
  assert.equal(drop(1).ve,4);
  assert.equal(drop(-1).nextSeed,2299750344); // Skipped three draws for speed and size.
  assert.equal(drop(1).nextSeed,2888707665);
  const jet=shoulderDrop(1,2,3,2,0,1,4,.25,2,1,3,0,1,7561);
  assert.equal(jet.nextSeed,1781238842);
  assert.ok(jet.ve<0&&jet.vn>0&&jet.birth>4&&jet.birth<4.25);
});

test('a banked chine samples in world coordinates and retains its depth across a dry section',()=>{
  const angles=[-.23,.11,1.4],q=sceneAttitude(...angles);
  const offset=new T.Vector3(2,1,-.4).applyEuler(new T.Euler(...angles,'ZYX'));
  const p=hullProbe(23,-18,q.x,q.y,q.z,q.w,2,1,-.4);
  assert.ok(Math.abs(p.east-23-offset.x)<1e-12);
  assert.ok(Math.abs(p.north+18-offset.y)<1e-12);
  assert.ok(Math.abs(p.height-offset.z)<1e-12);
  const state=wetChine(0,1,0,23,-18,p.east,p.north,.1,1,p.height,.6,.1,-.2,1,.8,
    .3,.7,24,-17,.2,.5);
  assert.deepEqual(state,{weight:.3,reach:.7,x:24,y:-17,entry:.2,wet:.5,depth:.1-1-p.height});
});

test('fractional pontoon jets consume one trial per attempt and six more draws per emitted drop',()=>{
  const jet=dt=>pontoonJet(1,0,1,0,1,1,2,.1,dt,0,0,0,0,0,0,0,1,0,1,-1);
  assert.equal(jet(0).nextSeed,-1);
  const missed=jet(.003),hit=jet(.005);
  assert.equal(missed.more,0);
  assert.equal(missed.nextSeed,2699082456);
  assert.equal(hit.more,1);
  assert.equal(hit.nextSeed,missed.nextSeed);
  const drop=pontoonDrop(0,1,0,0,0,0,1,.005,10,3,1,2,0,hit.count,hit.nextSeed);
  assert.equal(drop.more,0);
  assert.equal(drop.nextSeed,224492389);
  assert.equal(planingDrop(0,1,0,1,.1,.2,.3,8,4,1,2,3,0,0,0,1,1,0,1,.05,0,2,-1).nextSeed,drop.nextSeed);
  assert.equal(impactDrop(0,0,0,1,.1,.2,3,0,-1).nextSeed,729687713);
});

test('the waterline uses the lens projection and budgets both camera passes',()=>{
  assert.deepEqual(portTarget(0,0,0,4),{columns:1,rows:1,samples:0});
  assert.deepEqual(portTarget(2560,1440,3,8),{columns:2023,rows:1138,samples:2});
  const lens=new T.PerspectiveCamera(60,16/9,.2,100);
  lens.zoom=2;
  lens.updateProjectionMatrix();
  const view=height=>portView(height,.3,lens.projectionMatrix.elements[5]);
  assert.equal(view(-.31).split,0);
  assert.equal(view(-.3).split,1);
  assert.equal(view(-.3).submerged,1);
  assert.equal(view(.3).submerged,0);
  assert.ok(Math.abs(view(0).slope-.28867513459)<1e-10);
});

// A sampled asymmetric profile. The renderer only interpolates the
// distances, widths, heights and lip deflections supplied by the FMU.
const sheets=new Float64Array(4*25*4);
for(let j=0;j<4;j++)for(let i=0;i<25;i++){
  sheets.set([i/6,.45+i/20,.16+.055*j,1],100*j+4*i);
}

test('only the immersed pontoon throws spray and stopping clears it', () => {
  const strips=new Float64Array(36),sources=new Float64Array(84),drops=[];
  const spray=pontoonSpray(T,new T.Scene(),()=>0,()=>({
    emit(...args){drops.push(args);},clear(){drops.length=0;},dispose(){},draw(){}
  }));
  const jets=[1,-1].flatMap(y=>[1,-1].flatMap(s=>[2,y+s*.15,2,s*2,2,.05]));
  const sample=(t,u)=>spray.sample(t,new T.Vector4(0,0,0,u),[u,0],jets,t,strips,sources,sheets,3);
  const [port,starboard]=spray.points.children;
  sample(0,8);
  assert.ok(!port.visible&&!starboard.visible);
  strips[11]=.05;sources[26]=.2;
  sample(.05,8);
  assert.ok(port.visible&&!starboard.visible);
  assert.ok(drops.length>0&&drops.every(row=>row.every(Number.isFinite)&&row[1]>0));
  sample(.1,0);
  assert.ok(!port.visible&&!starboard.visible);
  assert.equal(drops.length,0);
  spray.dispose();
});

test('pontoon shoulders damp jet steps in hull axes and reset when lifted', t => {
  const spray=pontoonSpray(T,new T.Scene(),()=>0,()=>({emit(){},clear(){},dispose(){},draw(){}}));
  t.after(()=>spray.dispose());
  const strips=new Float64Array(36),sources=new Float64Array(84),jets=new Float64Array(24);
  strips[11]=.05;sources[26]=.2;
  jets.set([2,1.15,2,2,2,.05]);
  const sheet=spray.points.children[0],xyz=sheet.geometry.attributes.position;
  const sample=(time,boatX)=>{
    spray.sample(time,new T.Vector4(boatX,0,0,6),[6,0],jets,time,strips,sources,sheets,3);
    return xyz.getX(0)-boatX;
  };
  const start=sample(0,0);
  jets[0]-=.4;
  const after=sample(.04,.24);
  assert.ok(after<start&&after>start-.12);
  const later=sample(.08,.48);
  assert.ok(later<after&&later>start-.22);
  jets[4]=0;
  sample(.12,.72);
  assert.ok(sheet.visible);
  strips[11]=0;
  sample(.16,.96);
  assert.ok(!sheet.visible);
  strips[11]=.05;jets[4]=2;
  assert.ok(Math.abs(sample(.2,1.2)-(start-.4))<1e-5);
});

test('a lifted bow releases spray from the wet aft V and stops when clear of the water', () => {
  const drops=[],hull=new Float64Array(12*24),strips=new Float64Array(36);
  let probes=0;
  const spray=planingSpray(T,new T.Scene(),()=>{probes++;return 0;},()=>({
    emit(...args){drops.push(args);},clear(){drops.length=0;},dispose(){},draw(){}
  }));
  for(let i=0;i<12;i++){
    const x=i-4,k=24*i;
    hull[k+4]=1.5;
    hull.set([x,1.25,.14,x,0,i<4?-.25:.1,x,-1.25,.14],k+9);
  }
  const sample=(t,z)=>spray.sample(t,[0,0,z,0,0,0],hull,16,null,t,strips,null,.8,sheets,3);
  sample(0,0);sample(.05,0);
  const sheet=spray.points.children[0];
  assert.ok(sheet.visible&&drops.length>0);
  assert.ok(drops.every(row=>row[0]<0&&row.every(Number.isFinite)));
  const inboard=drops.filter(row=>Math.abs(row[1])<.35);
  const chine=drops.filter(row=>Math.abs(row[1])>1.2);
  assert.ok(inboard.length&&chine.length);
  assert.ok(Math.max(...inboard.map(row=>row[6]))<Math.max(...chine.map(row=>row[6])));
  probes=0;
  sample(.1,1);
  assert.equal(probes,36); // Both chines share the same keel reading at each station.
  assert.equal(sheet.visible,false);
  spray.dispose();
});

test('a narrow bow sheet samples the water by width while keeping both feet on the slope', t => {
  const group = new T.Group();
  let calls = 0;
  const level = (x, y) => .1*x - .03*y;
  const sheet = bowSheet(T, group, (x, y) => { calls++; return level(x, y); });
  t.after(sheet.dispose);
  sheet.update(0, 3, 1, .6, .8, .2, sheets, .01, .05);
  const {position, uv} = group.children[0].geometry.attributes;
  assert.ok(calls > 0 && calls < position.count / 8);
  for (let i = 0; i < position.count / 2; i++) {
    if (uv.getY(i) !== 0 && uv.getY(i) !== 1) continue;
    assert.ok(Math.abs(position.getZ(i) - level(position.getX(i), position.getY(i)) + .008) < .00001);
  }
});

test('breaking sheets curl independently and meet the water on both edges', t => {
  const group = new T.Group();
  const sheet = bowSheet(T, group, () => .25);
  t.after(sheet.dispose);
  for (let side = 0; side < 2; side++) sheet.update(side, 0, 0, 1, 0, 17, sheets, 1, .05);
  const {position, uv} = group.children[0].geometry.attributes;
  let overhang = false, different = false;
  for (let i = 0; i < position.count / 2; i++) {
    const z = position.getZ(i);
    assert.ok(Number.isFinite(z));
    if (uv.getY(i) === 0 || uv.getY(i) === 1) {
      assert.ok(Math.abs(z - .25) < .01);
    } else {
      if (position.getY(i) < position.getY(i - 1)) overhang = true;
      if (Math.abs(z - position.getZ(i + position.count / 2)) > .02) different = true;
    }
  }
  assert.ok(overhang && different);
  // Only foam texture coordinates may drift while the model is steady.
  const first=position.array.slice();
  for(let side=0;side<2;side++)sheet.update(side,0,0,1,0,17,sheets,1,.10);
  assert.deepEqual(position.array,first);
});

test('planing contact starts on the wet V and aeration decays across quiet packets', t => {
  const hull=new Float64Array(12*24),strips=new Float64Array(36);
  const spray=planingSpray(T,new T.Scene(),()=>0,()=>({emit(){},clear(){},dispose(){},draw(){}}));
  t.after(()=>spray.dispose());
  hull[4]=1.5;
  hull.set([0,1.25,.30,0,0,-.10,0,-1.25,.30],9);
  const sample=(time,support,z=0)=>spray.sample(time,[0,0,z,0,0,0],hull,14,null,time,strips,null,support,sheets,3);
  sample(0,.85);
  const [port,starboard]=spray.contacts;
  assert.ok(port.y>.3&&port.y<.4&&starboard.y===-port.y);
  assert.ok(port.y+port.z>1.2);
  const power=port.w;
  sample(.1,0);
  assert.ok(port.w<power&&port.w>power*.7);
  for(let i=2;i<=20;i++)sample(i/10,0);
  assert.ok(port.w<power*.02);
  sample(2.1,1,1);
  assert.equal(port.w,0);
  assert.equal(starboard.w,0);
});

test('sloshing reflects from the walls, conserves water and recedes from the high side', () => {
  const water = compartmentWater(33,33,1.61,2.5);
  function sample(time,mean,force) {
    const d = water.update(time,mean,0,force);
    assert.ok(d.every(h => h >= 0));
    assert.ok(Math.abs(d.reduce((a,b) => a+b,0)/d.length - mean) < 1e-10);
    return d;
  }
  for(let i=0;i<=90;i++) {
    const d = sample(i/30,.18,i<30 ? 1.35 : 0);
    if(i===30)assert.ok(d.at(-17)-d[16] > .2);
    if(i===90)assert.ok(d[16]-d.at(-17) > .04);
  }
  for(let i=0;i<water.level.length;i++)water.level[i]=.01*(i%33-16);
  const shallow = sample(3.04,.01,0);
  assert.ok(shallow.some(h => h === 0));
  assert.ok(sample(3.08,0,0).every(h => h === 0));
});
