import assert from 'node:assert/strict';
import test from 'node:test';
import {carriedSlots, fleetWriter, fleetClock, fleetCommand, fleetDeadline} from '../viewer/match-step.mjs';
import {BreakupEmitter,FleetBatches,FleetComponent,FleetDeparture,FleetNotice,FleetPublication,FleetRate,FleetMount,FleetObservation,FleetPiece,FlightExercise,FlightReport,ImpactSelection,MotorWake,WakeLayout} from '../viewer/generated/flight.mjs';

test('fleet record carries the same kinematics, buttons and mounts as the host', () => {
  const slots={hudHeading:1,hudBank:2,hudPitch:3,heightAboveAirport:4,crashTime:0};
  const write=fleetWriter([{manual:true,slots},{manual:false,slots}], s=>s==='cannon'||s==='flare');
  const carried=Float64Array.from({length:carriedSlots*8},(_,i)=>i+1);
  const frame={poses:new Float64Array([5,6,7,1]),instruments:[-1,90,.1,-90,345],carried};
  const data=write([frame,{...frame,carried:undefined}]);
  assert.deepEqual([...data.slice(0,13)],[5,6,7,Math.PI/2,-Math.PI/2,.1,345,0,1,0,1,1,0]);
  assert.deepEqual(data.slice(13,61),carried);
  assert.equal(data.length,122);
  assert.ok(data.slice(68).every(x=>!x));
  assert.throws(()=>write([{...frame,carried:carried.slice(1)}]),/Incomplete/);
  assert.throws(()=>write([{...frame,carried:carried.slice(0,8)}]),/Incomplete/);
});

test('speed changes group ticks without moving the reduced control sample', () => {
  const schedule=fleetClock(true);
  function expect(next,rate,sample,count) {
    assert.deepEqual(next(rate),{sample,count,stepSize:.04,budgetMs:40/rate,periodMs:count*40/rate});
  }
  expect(schedule,1,true,1);
  expect(schedule,20,false,3);
  expect(schedule,20,true,4);
  expect(schedule,10,true,2);
  expect(schedule,1,false,1);
  expect(schedule,1,false,1);
  expect(schedule,1,true,1);
  const full=fleetClock(false);
  for(const speed of [1,4,10,20])expect(full,speed,true,1);
});

test('short pauses preserve the accelerated clock and tab suspension bounds catch-up', () => {
  assert.equal(fleetDeadline(100,135,8,20),108);
  assert.equal(fleetDeadline(100,2000,8,20),1920);
  assert.equal(fleetDeadline(100,2000,40,1),1960);
  assert.equal(fleetDeadline(100,100,40,1),140);
});

test('the shared flight models sample the tracking task and suppress contradictory radio events',()=>{
  assert.deepEqual(FlightExercise({rollDraw:0,pathDraw:1,speedDraw:.5}),{bank:-.44,path:.065,speed:190});
  const sample={health:78,previousHealth:96,engine:34,threat:0,previousThreat:1,
    departing:0,previousDeparting:0,trackingTarget:0,previousTracking:0,firing:0,previousFiring:0,
    hasTarget:0,previousTarget:0,terrain:0,previousTerrain:0};
  const active=changes=>Object.entries(FlightReport({...sample,...changes})).filter(([,v])=>v).map(([key])=>key);
  assert.deepEqual(active({}),['fire']);
  assert.deepEqual(active({engine:35}),['hit']);
  assert.deepEqual(active({health:96}),['clear']);
  assert.deepEqual(active({health:0,previousTerrain:1}),[]);
});

test('a burst keeps its camera impulse through subsequent sparks on either wing',()=>{
  for(const [part,side] of [1,-1,1,-1,0,0,0].entries()){
    const select=(burst,previousStrength,interval)=>ImpactSelection({part,burst,previousStrength,interval});
    assert.deepEqual(select(1,1,.1),{strength:1,side});
    assert.equal(select(0,1,1.249).strength,0);
    assert.deepEqual(select(0,1,1.25),{strength:.46,side});
    assert.deepEqual(select(0,.46,0),{strength:.46,side});
  }
});

test('wreck fire loses speed at contact and gives way to a separate smoke trail',()=>{
  const sample=(fire,onGround)=>BreakupEmitter({fire,smoke:.7,onGround,eastSpeed:3,northSpeed:4,climb:-12});
  assert.deepEqual(sample(.5,0),{burning:1,level:17.5,speed:13,trail:0});
  assert.deepEqual(sample(1,1),{burning:1,level:0,speed:0,trail:0});
  assert.deepEqual(sample(0,1),{burning:0,level:35,speed:0,trail:.7});
  const motor=WakeLayout({motor:1}),surface=WakeLayout({motor:0});
  assert.deepEqual(motor,{steps:24,smokeSample:24,flameLayer:2,glowDiameter:1.82});
  assert.deepEqual(surface,{steps:16,smokeSample:8,flameLayer:3,glowDiameter:1.82});
});

test('formation samples use the same clearance and terrain thresholds on both hosts',()=>{
  const sample=(height,terrain,pullUp)=>FleetObservation({height,terrain,pullUp,hudHeading:180,hudPitch:45,crashTime:-1});
  assert.deepEqual(sample(7,0,0),{heading:Math.PI,pitch:Math.PI/4,crashed:0,onRunway:1,climbed:0,low:1,terrainAlert:0});
  assert.equal(sample(8,0,0).onRunway,0);
  assert.equal(sample(15,0,0).low,0);
  assert.equal(sample(110,1,0).climbed,0);
  assert.equal(sample(111,0,1).climbed,1);
  assert.equal(sample(110,1,0).terrainAlert,1);
  assert.equal(sample(111,0,1).terrainAlert,1);
});

test('surface wakes follow the damage fraction and exhaust follows the released piece',()=>{
  assert.deepEqual(FleetComponent({health:100}),{damage:0,damaged:0,detached:0});
  assert.deepEqual(FleetComponent({health:73}),{damage:.27,damaged:1,detached:0});
  assert.deepEqual(FleetComponent({health:0}),{damage:1,damaged:1,detached:1});
  const plume=(glow,smoke)=>MotorWake({x:1,y:2,z:3,dx:0,dy:-1,dz:0,glow,smoke});
  assert.deepEqual(plume(1,0),{east:1,north:3.48,up:3,active:1});
  assert.equal(plume(0,.5).active,1);
  assert.equal(plume(0,0).active,0);
});

test('the committed rack controls equipment in carried entity order', () => {
  assert.deepEqual(FleetBatches({aircraft:4}),{AIM9X:24,Cannon:4,Pylon:16,CannonRound:600,Tracer:160});
  for(let rack=0;rack<64;rack++){
    for(const portHealth of [0,100])for(const starboardHealth of [0,1]){
      for(let entityId=0;entityId<=8;entityId++){
        const row=FleetMount({entityId,rack,portHealth,starboardHealth});
        const occupied=entityId>=2 && entityId<8 && (rack & (1<<(entityId-2)))!==0;
        const attached=entityId>=4 && entityId<8 && (entityId%2?starboardHealth:portHealth)>0;
        assert.deepEqual(row,{AIM9X:+occupied,Pylon:+attached});
      }
    }
  }
});

test('only a cannon round can carry a tracer', () => {
  for(const missile of [false,true])for(const tracer of [false,true]){
    assert.deepEqual(FleetPiece({missile,tracer}),{AIM9X:+missile,CannonRound:+!missile,Tracer:+(!missile&&tracer)});
  }
});

test('muzzle flashes require a live mounted gun and keep the shared tracer phase',async()=>{
  const {FleetEmitter,CannonFlash}=await import('../viewer/generated/flight.mjs');
  const src={seat:3,elapsed:4.125,health:88,mounted:1,flash:0.04};
  assert.deepEqual(FleetEmitter(src),{active:1,cannon:1,muzzle:1,seed:7.125});
  for(const change of [{health:0},{mounted:0},{flash:0}]){
    assert.equal(FleetEmitter({...src,...change}).muzzle,0);
  }
  for(let rounds=1;rounds<=500;rounds++){
    assert.deepEqual(CannonFlash({rounds}),{duration:.07,tracer:+(rounds%4===0)});
  }
});

test('damage wakes have unique per-seat seeds and follow the attachment until separation',async()=>{
  const {SurfaceEmitter}=await import('../viewer/generated/flight.mjs');
  const seeds=new Set();
  for(let seat=0;seat<8;seat++)for(let surface=0;surface<7;surface++){
    const sample=(health,hasEmitter=1)=>SurfaceEmitter({seat,surface,health,hasEmitter});
    assert.equal(sample(100).active,0);
    assert.equal(sample(1).active,1);
    assert.equal(sample(1).useEmitter,0);
    assert.equal(sample(0).useEmitter,1);
    assert.equal(sample(0,0).useEmitter,0);
    assert.equal(sample(0).seed,8*seat+surface);
    seeds.add(sample(0).seed);
  }
  assert.equal(seeds.size,56);
});

test('a committed climb releases departure and component damage waits for a control sample',()=>{
  const seat={manual:false,components:[100,100,100]};
  const pilot={reference:[1,2,3],components:[100,70,100]};
  const batch={sample:true,stepSize:.04,count:1,budgetMs:40};
  function commit(height,starting=0){
    const {onRunway,climbed}=FleetObservation({height,hudHeading:0,hudPitch:0,terrain:0,pullUp:0,crashTime:-1});
    seat.departing=FleetDeparture({starting,onRunway,climbed,departing:seat.departing??0}).nextDeparture;
    return fleetCommand(seat,pilot,batch);
  }
  const first=commit(0,1);
  assert.equal(first.follow,undefined);
  assert.deepEqual([...first.loss],[0,.3,0]);
  assert.equal(commit(110).loss,undefined);
  assert.equal(seat.departing,1);
  pilot.components=[100,70,90];
  batch.sample=false;
  assert.deepEqual(commit(111),{step:.04,count:1,budgetMs:40,follow:undefined,loss:undefined});
  batch.sample=true;
  const released=commit(70);
  assert.equal(released.follow,pilot.reference);
  assert.deepEqual([...released.loss],[0,.3,.1]);
  assert.equal(commit(0).follow,pilot.reference);
  assert.equal(commit(0,1).follow,undefined);
  assert.equal(commit(20,1).follow,pilot.reference);
  seat.manual=true;
  assert.equal(commit(150).follow,undefined);
});

test('formation notices are edge-triggered and visible even during suppressed publications',()=>{
  const press={tapped:1,previousRack:3,rack:3,missiles:2,low:1};
  const result=values=>FleetNotice({...press,...values}).message;
  assert.equal(result({tapped:0}),0);
  assert.equal(result({rack:1}),0);
  assert.equal(result({missiles:0}),1);
  assert.equal(result({}),2);
  assert.equal(result({low:0}),3);
  const publication={starting:0,rate:10,message:0,detail:0};
  assert.equal(FleetPublication(publication).immediate,0);
  for(const change of [{starting:1},{rate:0},{message:result({})},{detail:1}]){
    assert.equal(FleetPublication({...publication,...change}).immediate,1);
  }
});

test('loss and result playback cap acceleration but preserve slow motion',()=>{
  const rate=(requested,showingLoss,decided)=>FleetRate({requested,showingLoss,decided}).rate;
  assert.equal(rate(20,0,0),20);
  for(const [loss,end] of [[1,0],[0,1],[1,1]]){
    assert.equal(rate(20,loss,end),1);
    assert.equal(rate(.25,loss,end),.25);
    assert.equal(rate(0,loss,end),0);
  }
});
