import assert from 'node:assert/strict';
import {test} from 'node:test';
import widgets, {ChoiceAdvance, ControlFace, EffectsLevel, SceneSurface, ControlGate, DrawerInset, legend, LoadProgress, PilotMotion, ShaftLever, StickDemand, timeline} from '../viewer/gui-actions.mjs';
import {BoatHelm,OceanFrame,OceanWindow,WalkingPoll} from '../viewer/gui-actions.mjs';
import {boatReadout} from '../viewer/keyboard-sticks.mjs';
import {TimingAdvance,TimingBatch,TimingCadence,TimingChoice,TimingCost,TimingCursor,TimingJob,TimingPanel,
  TimingPeak,TimingPhases,TimingRates,TimingRefresh,TimingScale,TimingScene,TimingSegment,TimingStatus} from '../viewer/gui-actions.mjs';
import {emptyLedger,timingCategories,timingLedger,timingWindow,timingWork} from '../viewer/worker-profile.mjs';
import {launcher, readyStep, startup} from '../viewer/gui-launcher.mjs';
import {visibleImages, imageRect} from '../viewer/chart-imagery.mjs';
import {layers, OverlayDensity, MapGesture, MapPinch, style} from '../viewer/gui-charts.mjs';
import {paintRunways, runwayAxes} from '../viewer/chart-runways.mjs';
import {drawerTransition, instrumentPanel, mapLayout as layout, moveChart, preferences, section} from '../viewer/session-controls.mjs';
import {instruments,liveHeading} from '../viewer/session-instruments.mjs';
import {contacts, formation, FlightPad, pilotInputs} from '../viewer/gui-f16-deck.mjs';
import {flightControls, flightInputs, flightReadouts, mountVehicleKeys} from '../viewer/worlds/city/flight-controls.mjs';
import {mountDeckKeys} from '../viewer/worlds/city/flight-deck.mjs';
import {telemetryAudio} from '../viewer/model-audio.mjs';
import flightCommands from './flight-commands.json' with {type:'json'};
import {flightReadout} from '../viewer/worlds/city/flight-instruments.mjs';

import {readFile} from 'node:fs/promises';
import {createRequire} from 'node:module';
import {join} from 'node:path';
import {pathToFileURL} from 'node:url';
import {parseArgs} from 'node:util';
import {buildScene} from '../build-weather-runtime.mjs';

const {values} = parseArgs({options:{scene:{type:'string'}}});
const folder=buildScene(values.scene);
const runtime=await import(pathToFileURL(join(folder,'rumoca_scene.js')));
await runtime.default({module_or_path:await readFile(join(folder,'rumoca_scene_bg.wasm'))});
const mapLayout=layout.bind(null,runtime);

test('axis and lever controls share their key order, precision and endpoint direction', () => {
  const face=(axis,lever,positiveLeft)=>ControlFace({axis,lever,positiveLeft,precision:legend.controlPrecision});
  assert.deepEqual(face(1,0,1),{slider:1,spring:1,reverseKeys:0,leftEnd:1,rightEnd:0,increment:.01});
  assert.deepEqual(face(0,1,0),{slider:1,spring:0,reverseKeys:1,leftEnd:0,rightEnd:1,increment:.01});
  assert.equal(face(0,0,0).reverseKeys,0);
});

test('a second command can press and release without centering an active axis', t=>{
  const createElement = tag => Object.assign(new EventTarget(),{
    tag,dataset:{},children:[],append(...nodes){this.children.push(...nodes);},
    replaceWith(){}, matches(selector){return selector===':active' && this.active;},
    setAttribute(name,value){this[name]=value;},
    querySelectorAll(tag){return this.children.filter(child=>child.tag===tag);},
    querySelector(tag){return this.querySelectorAll(tag)[0];},
  });
  globalThis.document={createElement};
  t.after(()=>{delete globalThis.document;});
  const list=createElement('div'), levels=[];
  list.insertBefore=node=>list.append(node);
  const adjustments=[
    {id:'helmLever',bank:'Helm',gesture:'axis',positive_left:true,unit:'1',min:-1,max:1,neutral:0},
    {id:'centerLamp',bank:'Lights',gesture:'button',unit:'1'},
  ];
  for (const {id} of adjustments) {
    const row=createElement('div');
    row.dataset.control=id;
    row.firstChild={textContent:id,after:node=>row.append(node)};
    list.append(row);
  }
  const [helm,lamp]=list.children;
  const update=instrumentPanel(list,{adjustments,gauges:[]},(...entry)=>levels.push(entry),
    ()=>{},new AbortController().signal);
  const input=helm.querySelector('input');
  input.active=true;
  input.valueAsNumber=-.66;
  input.dispatchEvent(new Event('input'));
  for(const level of [0,1,0]){
    update([-.66,level],[],[]);
    assert.equal(lamp.querySelector('output').value,level.toFixed(legend.controlPrecision));
  }
  input.dispatchEvent(Object.assign(new Event('keyup'),{code:'KeyJ'}));
  assert.deepEqual(levels,[['helmLever',-.66]]);
  input.dispatchEvent(new Event('pointerup'));
  assert.deepEqual(levels.at(-1),['helmLever',0]);
  input.active=false;
  input.dispatchEvent(new Event('input'));
  input.dispatchEvent(Object.assign(new Event('keyup'),{code:'ArrowLeft'}));
  assert.deepEqual(levels.at(-1),['helmLever',0]);
});

test('a local basin uses its own datum and muted effects leave music independent', () => {
  const surface=(ocean,grid,hasDatum,datum)=>SceneSurface({ocean,grid,hasDatum,datum});
  assert.deepEqual(surface(0,1,0,0),{water:0,level:0,showGrid:1});
  assert.deepEqual(surface(1,0,0,0),{water:1,level:0,showGrid:0});
  assert.deepEqual(surface(0,1,1,-2.5),{water:1,level:-2.5,showGrid:0});
  const level=(live,foreground,enabled)=>EffectsLevel({live,foreground,enabled,volume:75});
  assert.deepEqual(level(1,1,1),{listening:1,gain:.75,playing:1});
  assert.deepEqual(level(1,1,0),{listening:1,gain:0,playing:0});
  assert.equal(level(0,1,1).playing,0);
  assert.equal(level(1,0,1).listening,0);
});

test('a blocked command reports the first interlock and never appears pressed', () => {
  const gate = (level, requiredLevel, inhibitorLevel) => ControlGate({
    level,hasRequirement:Number(requiredLevel !== undefined),requiredLevel:requiredLevel ?? 0,inhibitorLevel,
    hasFeedback:0,feedbackKnown:0,feedback:0,
  });
  assert.deepEqual(gate(1,0,1),{blocker:1,notice:1,command:0,pressed:0});
  assert.deepEqual(gate(1,1,-1),{blocker:2,notice:2,command:0,pressed:0});
  assert.deepEqual(gate(1,undefined,0),{blocker:0,notice:0,command:1,pressed:1});
  assert.deepEqual(gate(.5,1,0),{blocker:0,notice:0,command:.5,pressed:0});
  assert.equal(gate(-.75,1,0).command,-.75);
});

test('scene actions restore focus while inline adjustments keep the drawer open', () => {
  for(const id of ['cycleCamera','resetCamera','map','timeline','pause','respawn']){
    assert.equal(widgets[id].dismissDrawer,true,id);
  }
  for(const id of ['stats','quality','sound'])assert.ok(!widgets[id].dismissDrawer,id);
});

test('nested shortcuts, interface visibility and dock folding release the current page', () => {
  const step = drawerTransition, back = widgets.mainMenu.drawerKey;
  assert.equal(back,'back');
  const root = {current:undefined,folded:false,hidden:false};
  const settings = step('settings',root);
  const graphics = step('graphics',settings);
  assert.equal(graphics.current,'graphics');
  assert.deepEqual(step('quality',graphics),graphics);
  assert.deepEqual(step(back,graphics),settings);
  assert.deepEqual(step(back,settings),root);
  for (const id of ['graphics','close','map','pause','resetCamera','timeline']) {
    assert.deepEqual(step(id,graphics),root,id);
  }
  const hidden = step('uiVisibility',graphics);
  assert.deepEqual(hidden,{...root,folded:true,hidden:true});
  const folded = step('uiVisibility',hidden);
  assert.deepEqual(folded,{...root,folded:true});
  assert.deepEqual(step('dockToggle',settings),folded);
  assert.deepEqual(step('dockToggle',folded),root);
  for (const prior of [hidden,folded]) assert.deepEqual(step('controls',prior),{...root,current:'controls'});
});

test('restoring the instruments drawer only resets switches with a declared local value', () => {
  const drawer = {current:'instruments',folded:false,hidden:false};
  assert.deepEqual(drawerTransition('defaults',drawer),drawer);
  for (const id of ['pause','radioPlay','shuffle','graphicsStats']) assert.equal(widgets[id].initialValue,undefined,id);
  const prefs = preferences();
  for (const id of ['sound','voice','stats','telemetry']) prefs.setToggle(id,!prefs.checked(id));
  prefs.reset();
  for (const id of ['sticks','compass','map','minimize','physics','timeline','airFlow','currentFlow','panelPressure']) {
    assert.equal(widgets[id].initialValue,'false',id);
    assert.equal(prefs.checked(id),false,id);
  }
  for (const id of ['sound','voice','bodyAxes','hullSections']) assert.equal(prefs.checked(id),true,id);
  assert.equal(widgets.timeline.notify,'timeline');
});

test('unavailable services suppress a restored switch and pin without deleting either', () => {
  const prefs = preferences();
  prefs.setToggle('telemetry',true);
  prefs.pin('map');
  assert.equal(prefs.display('telemetry',false,false).checked,0);
  assert.equal(prefs.display('telemetry',true).checked,1);
  assert.equal(prefs.display('telemetry',true).expandHeader,1);
  assert.equal(prefs.display('telemetry',false).expandHeader,0);
  assert.equal(prefs.display('map',false,false).visiblePin,0);
  assert.equal(prefs.display('map').visiblePin,1);
  assert.equal(prefs.display('map',true).useActiveLabel,0);
  assert.equal(prefs.display('pause',true).useActiveLabel,1);
  assert.equal(prefs.display('pause',false).useActiveLabel,0);
});

test('digital, analog and held lever commands obey the selected input authority', () => {
  const inputs={keyPositive:.7,keyNegative:0,analogPositive:.4,analogNegative:.1,gain:2};
  assert.equal(StickDemand(inputs).demand,1);
  const shaft={forwardKey:1,reverseKey:0,forwardAxis:0,reverseAxis:0,fast:0,fine:0,
    enabled:1,leverHeld:0,leverPercent:-40,retained:0,position:0,elapsed:0};
  assert.deepEqual(ShaftLever(shaft),{command:.72,percent:72});
  assert.equal(ShaftLever({...shaft,fast:1,fine:1}).command,.25);
  assert.deepEqual(ShaftLever({...shaft,leverHeld:1}),{command:-.4,percent:-40});
  assert.equal(ShaftLever({...shaft,leverHeld:1,enabled:0}).command,0);
  const pilot={pitch:.4,roll:-.25,throttle:1,yaw:-1,gain:2,enabled:1};
  assert.deepEqual(PilotMotion(pilot),{forward:.8,left:.5,climb:1,turn:-1});
  assert.deepEqual(PilotMotion({...pilot,enabled:0}),{forward:0,left:0,climb:0,turn:0});
});

test('Ocean maintained and spring levers share signed steering, targets and tachometer units',()=>{
  const lever={forwardKey:1,reverseKey:0,forwardAxis:0,reverseAxis:0,fast:0,fine:0,
    enabled:1,leverHeld:0,leverPercent:0,retained:1,position:.95,elapsed:.075};
  assert.equal(ShaftLever(lever).command,1);
  assert.equal(ShaftLever({...lever,forwardKey:0}).command,.95);
  assert.equal(ShaftLever({...lever,position:-.95,forwardKey:0,reverseKey:1}).command,-1);
  const controls={throttle:-.5,yaw:0,wheel:.25,away:0,tender:1,auxiliary:0};
  assert.deepEqual(BoatHelm(controls),{atHelm:1,steering:.25,speed:-1,turn:.0625});
  assert.equal(BoatHelm({...controls,auxiliary:1}).steering,0);
  assert.equal(BoatHelm({...controls,auxiliary:1,tender:0,yaw:-.8}).steering,-.8);
  assert.equal(BoatHelm({...controls,away:1}).atHelm,0);
  assert.equal(boatReadout(820.5,-1,0),'821 rpm · -1.9 kn');
  assert.equal(boatReadout(0,0,.01),'Starting engine…');
});

test('Ocean preview, online sailing and walking clocks preserve the unserved interval',()=>{
  const input={now:200,prior:0,ready:1,running:1,hidden:0,pending:.01,
    rate:1,online:0,sailing:0,split:0,preview:1,catchUp:.25};
  const frame=OceanFrame(input);
  assert.equal(frame.elapsed,.075);
  assert.equal(frame.ticks,8);
  assert.equal(OceanFrame({...input,hidden:1}).budget,0);
  assert.equal(OceanFrame({...input,preview:0,split:1}).ticks,10);
  const sailing=OceanFrame({...input,online:1,sailing:1,preview:0});
  assert.equal(sailing.expired,8);
  assert.equal(sailing.expiredMs,160);
  const window=OceanWindow({pending:sailing.budget,accepted:2,step:sailing.step,limit:0,online:1});
  assert.equal(window.expired,1);
  assert.ok(Math.abs(window.remainder-.01)<1e-12);
  const poll={paused:0,hidden:0,failed:0,started:0,elapsedMs:4};
  assert.equal(WalkingPoll(poll).delayMs,16);
  assert.equal(WalkingPoll({...poll,failed:1}).retry,0);
  assert.equal(WalkingPoll({...poll,failed:1,started:1}).delayMs,996);
  assert.equal(WalkingPoll({...poll,hidden:1,elapsedMs:0}).delayMs,250);
});

test('the city pilot replays native switches, command limits, requests and brake latch', () => {
  const variables = Object.values(pilotInputs).map(({id:name,neutral}) => ({name,causality:'input',start:[neutral]}));
  const names = flightInputs(variables);
  let held, hints, time=0, frame={};
  const pilot = flightControls(variables,code=>Number(code===held),rows=>hints=new Map(rows),0,
    {parked:true,read:name=>frame[name],clock:()=>time});
  assert.equal(hints.get('J'),pilotInputs.headingHold.label);
  assert.equal(hints.get('Y'),pilotInputs.altitudeHold.label);
  assert.equal(hints.get('Shift + I'),'Flashlight');
  assert.equal(hints.get('I'),'Map / ILS');
  assert.deepEqual(pilot.holds.map(c=>c.feedback),['autopilotEngaged','headingHoldActive','altitudeHoldActive']);
  for (const [code,expected,sample] of flightCommands) {
    frame = {overSpeedAlert:0,...sample};
    time += .02;
    held = code;
    if (code) pilot.toggle(code);
    const commands = pilot.step(.02);
    for (const [name,value] of Object.entries(expected)) {
      const index = names.indexOf(name);
      assert.equal(index<0 ? pilot.read(name) : commands[index],value,code+' '+name);
    }
  }
  held = '';
  pilot.reset();
  assert.equal(pilot.read('overSpeedAlert'),0);
  assert.equal(pilot.step(.02)[names.indexOf('fuelServiceRequest')],0);
  assert.equal(pilot.parked,true);
  pilot.holdBrake(true);
  pilot.holdBrake(false);
  assert.equal(pilot.step(.02)[names.indexOf('brakeCommand')],0);
});

test('the flight worker accepts its initial open message before loading scenery',async t=>{
  const responses = [];
  globalThis.self = {postMessage:message=>responses.push(message)};
  t.after(()=>{delete globalThis.self;});
  t.mock.method(globalThis,'fetch',async()=>({ok:false}));
  // A top-level await anywhere in the worker graph can drop the first message.
  createRequire(import.meta.url)('../viewer/worlds/city/flight-worker.mjs');
  await self.onmessage({data:{open:{world:'purdue-airport'},steps:[]}});
  assert.match(responses.at(-1).error,/no runtime for purdue-airport/);
});

test('deck lamps follow committed input readouts and omit unavailable switches and request counters',()=>{
  const variables = Object.values(pilotInputs).filter(c=>c!==pilotInputs.strobes)
    .map(({id:name,neutral})=>({name,causality:'input',start:[neutral]}));
  variables.push({name:'landingGearExtension',causality:'output'},{name:'wheelLoad',causality:'output'});
  const inputs = flightInputs(variables), names = flightReadouts(variables);
  for (const name of ['gearCommand','throttle','brakeCommand','engineCutoffCommand','wheelLoad'])
    assert.ok(names.includes(name),name);
  for (const name of ['strobeCommand','towerRequest','fuelServiceRequest'])
    assert.ok(!names.includes(name),name);
  const sample = Float64Array.from(names,name=>Number(name==='gearCommand'||name==='landingGearExtension'));
  const pilot = flightControls(variables,()=>0,()=>{},.55,{read:name=>sample[names.indexOf(name)]});
  pilot.toggle('KeyG');
  const commands = pilot.step(.02);
  assert.equal(pilot.gearDown,false);
  assert.equal(pilot.read('gearCommand'),1);
  sample[names.indexOf('gearCommand')] = commands[inputs.indexOf('gearCommand')];
  assert.equal(pilot.read('gearCommand'),0);
  assert.equal(pilot.read('landingGearExtension'),1);
});

test('flight warnings retrigger on rejected edges and expire on the committed clock',async()=>{
  const variables = Object.values(pilotInputs).map(({id:name,neutral}) => ({name,causality:'input',start:[neutral]}));
  const landing = {landingGearExtension:0,launchParked:0,calibratedAirspeed:175,overSpeedAlert:0,crashTime:-1};
  let time = 30;
  const pilot = flightControls(variables,()=>0,()=>{},.55,{read:name=>landing[name],clock:()=>time});
  const {audio} = JSON.parse(await readFile(new URL('../../../modelica/packs/RumPakStd/Entities/F16/model.json',import.meta.url)));
  const alarm = audio.find(c=>c.output==='overSpeedAlert');
  const {sample} = telemetryAudio([alarm],null,null,pilot.read).emitters[0];
  assert.equal(pilot.gearDown,false);
  assert.equal(pilot.parked,false);
  assert.equal(sample().trigger,0);
  pilot.toggle('KeyG');
  assert.equal(pilot.gearDown,false);
  assert.equal(sample().trigger,2);
  assert.equal(landing.overSpeedAlert,0);
  time += 1;
  pilot.toggle('KeyC');
  assert.equal(sample().trigger,3);
  time += 1.75;
  landing.overSpeedAlert = 1;
  pilot.step(.02);
  assert.equal(sample().trigger,3);
  time += .25;
  assert.equal(sample().trigger,1);
  landing.calibratedAirspeed = 100;
  pilot.toggle('KeyG');
  assert.equal(pilot.gearDown,true);
  pilot.reset();
  assert.equal(pilot.gearDown,false);
  assert.equal(sample().trigger,1);
});

test('cockpit shortcuts and pilot commands use distinct keys and skip browser shortcuts', () => {
  const variables = Object.values(pilotInputs).map(({id:name,neutral}) => ({name,causality:'input',start:[neutral]}));
  const names = flightInputs(variables);
  const target = new EventTarget(), held = new Set(), buttons = [];
  const pilot = flightControls(variables,code=>Number(held.has(code)),()=>{},0);
  const heading = () => pilot.step(.02)[names.indexOf('headingHoldCommand')];
  const {signal} = new AbortController();
  const key = (code,options={}) => {
    target.dispatchEvent(Object.assign(new Event('keydown',{cancelable:true}),{code,shiftKey:false,...options}));
    target.dispatchEvent(Object.assign(new Event('keyup'),{code}));
  };
  let active = true;
  mountVehicleKeys(target,pilot,null,held,signal);
  mountDeckKeys(target,()=>active,id=>buttons.push(id),null,signal);
  key('KeyI',{shiftKey:true});
  key('KeyI');
  assert.deepEqual(buttons,[69,88]);
  assert.equal(heading(),0);
  key('KeyJ');
  assert.equal(heading(),1);
  for (const modifier of ['ctrlKey','metaKey','altKey','repeat']) {
    key('KeyJ',{[modifier]:true});
    key('KeyI',{[modifier]:true});
    assert.equal(heading(),1,modifier);
  }
  active = false;
  key('KeyI');
  key('KeyJ');
  assert.deepEqual(buttons,[69,88]);
  assert.equal(heading(),0);
});

test('the city pilot hides unavailable commands and disarms hold when SAS is disabled', () => {
  const variables = Object.values(pilotInputs)
    .filter(c=>![pilotInputs.headingHold,pilotInputs.fuelLoad,pilotInputs.tower].includes(c))
    .map(({id:name,neutral})=>({name,causality:'input',start:[neutral]}));
  let hints;
  const pilot = flightControls(variables,()=>0,rows=>hints=new Map(rows),0);
  for (const key of ['J','O','T']) assert.equal(hints.has(key),false,key);
  assert.deepEqual(pilot.requests,[]);
  const state = sample => pilot.gate(pilotInputs.hold,id=>id==='autopilotEngaged' ? sample : undefined);
  pilot.toggle('KeyK');
  assert.equal(state().pressed,1);
  assert.equal(state().reason,'—');
  assert.equal(state(0).reason,'Armed');
  assert.equal(state(1).reason,'Active');
  assert.equal(pilot.gate(pilotInputs.altitudeHold).reason,'Disable Heading and altitude hold');
  pilot.setMode('SAS');
  assert.equal(state().pressed,1);
  pilot.setMode('Off');
  assert.equal(state().pressed,0);
  assert.equal(state(1).reason,'Enable Stability augmentation');
  pilot.toggle('KeyK');
  pilot.setMode('SAS');
  assert.equal(state().pressed,0);
  assert.equal(state(1).reason,'');
});

test('the city pilot uses the declared detents, resets every axis and limits trim to five degrees', () => {
  const variables = Object.values(pilotInputs).map(({id:name}) => ({name,causality:'input',start:[0]}));
  const names = flightInputs(variables);
  const pilot = flightControls(variables,()=>0,()=>{},0);
  const value = id => pilot.step(0)[names.indexOf(id)];
  const trim = pilot.trim;
  assert.equal(trim.adjust('KeyG'),false);
  for (const [key,id,label] of [['ArrowDown','elevatorTrim','Up'],['ArrowLeft','aileronTrim','Left'],['KeyD','rudderTrim','Right']]) {
    assert.equal(trim.adjust(key),true);
    assert.equal(Math.abs(value(id)),Math.PI/1800);
    assert.ok(trim.status().includes(label+' 0.1°'));
  }
  for (let n=0;n<80;n++) trim.adjust('ArrowDown');
  assert.equal(value('elevatorTrim'),-5*Math.PI/180);
  assert.ok(trim.status().includes('Pitch trim Up 5.0°'));
  assert.equal(trim.adjust('Home'),true);
  assert.equal(trim.status(),'');
  for (const id of ['elevatorTrim','aileronTrim','rudderTrim']) assert.equal(value(id),0);
  const partial = variables.filter(v => v.name!=='rudderTrim');
  assert.equal(flightControls(partial,()=>0,()=>{},0).trim,undefined);
});

test('pilot starts at the loaded pitch, separates parking from air brakes and obeys engine cutoff', () => {
  const variables = Object.values(pilotInputs).map(({id:name}) =>
    ({name,causality:'input',start:[name==='elevatorCommand' ? -0.025 : 0]}));
  const held = new Set(['KeyW','ArrowLeft','ArrowUp','KeyD']);
  const pilot = flightControls(variables,key=>Number(held.has(key)),()=>{},0,{parked:true});
  const sample = () => {
    const commands = pilot.step(1);
    return Object.fromEntries(flightInputs(variables).map((name,i)=>[name,commands[i]]));
  };
  const parked = sample();
  assert.deepEqual([parked.throttle,parked.brakeCommand,parked.speedBrakeCommand],[0,1,0]);
  assert.match(pilot.status(0,0,0),/Parking brake \(B\) · Engine off \(E\)/);
  pilot.toggle('KeyE');
  pilot.toggle('KeyB');
  pilot.holdBrake(true);
  const moving = sample();
  assert.deepEqual([moving.throttle,moving.brakeCommand,moving.speedBrakeCommand],[0.25,1,1]);
  assert.match(pilot.status(0,0,0),/Wheels unloaded/);
  assert.match(pilot.status(0,0,1),/Wheel brakes/);
  assert.equal(pilot.throttlePercent,25);
  assert.equal(moving.aileronCommand,10*Math.PI/180);
  assert.equal(moving.elevatorCommand,-0.025+8*Math.PI/180);
  assert.equal(moving.rudderCommand,-8*Math.PI/180);
  held.clear();
  pilot.holdBrake(false);
  const released = sample();
  assert.deepEqual([released.elevatorCommand,released.brakeCommand,released.speedBrakeCommand],[-0.025,0,0]);
  assert.match(pilot.status(0.5,Math.PI/6,0,Math.PI/18),/Flaps auto 10° · LEF 10° · Speed brakes 30°/);
  pilot.reset();
  assert.deepEqual([pilot.throttle,pilot.parked,pilot.engineOff],[0,true,true]);
});

test('touch stick saturates diagonally, respects the dead band and converts the cockpit readouts', () => {
  const pad = (pointerX,pointerY) => FlightPad({pointerX,pointerY,left:50,top:20,width:100});
  assert.deepEqual(pad(103,70),{thumbX:3,thumbY:0,west:0,east:0,north:0,south:0});
  const edge = pad(20,150);
  assert.ok(Math.abs(Math.hypot(edge.thumbX,edge.thumbY)-37)<1e-12);
  assert.equal(edge.south,edge.west);
  assert.equal(edge.east+edge.north,0);
  const frame = {airspeed:1852/36,heightAboveAirport:304.8,exhaustPower:0.505};
  const view = () => flightReadout(key=>frame[key]);
  assert.equal(view(),'100 KTAS · 1000 ft AGL');
  Object.assign(frame,{altitudeMSL:609.6,mach:1.15,exhaustPower:0.506,damage:0.112});
  assert.equal(view(),'100 KTAS · 2000 ft MSL · Mach 1.15 · Afterburner · Damage 11%');
});

test('open drawer reserves one camera edge and collapses without moving the view', () => {
  const inset=(panelWidth,visible=1)=>DrawerInset({visible,viewportWidth:1000,panelWidth,
    horizontalOverlap:panelWidth+20,verticalOverlap:360});
  assert.deepEqual(inset(650),{left:670,bottom:0});
  assert.deepEqual(inset(651),{left:0,bottom:360});
  assert.deepEqual(inset(651,0),{left:0,bottom:0});
});

test('Modelica menu hierarchy and renderer options have shared sources', () => {
  assert.deepEqual(section('').map(([id]) => id), ['controls','players','instruments','settings','menu']);
  assert.equal(widgets.renderer.choiceSource, launcher.renderer.choiceSource);
  assert.equal(launcher.renderer.choiceSource, 'renderers');
  for (const [id, widget] of Object.entries(widgets)) {
    if (widget.role === 'selector' && !widget.choiceSource) {
      assert(widget.choices.some(opt => opt.value === widget.initialValue), id);
    }
  }
});

test('training opens at the launcher and stays out of vehicle sessions', () => {
  assert.equal(launcher.training.role, 'link');
  assert.equal(new URL(launcher.training.href, 'https://localhost/').searchParams.get('training'), 'choose');
  assert.equal(widgets.training, undefined);
  assert.deepEqual(section('menu').map(([id]) => id), ['pause','respawn','spawn','mainMenu']);
  assert.equal(widgets.npc.section, 'players');
  assert.equal(widgets.radio.section,'instruments');
  assert.equal(widgets.diagnostics.section,'instruments');
  assert.equal(widgets.physics.section,'diagnostics');
  assert.equal(widgets.npc.requiresService, 'traffic');
});

test('the timing panel and worker wire keys follow the generated Modelica description', () => {
  const {phases, ranges, initialMs} = timeline;
  assert.deepEqual(Object.keys(timingCategories), phases.map(p => p.phase));
  assert.equal(new Set(phases.map(p => p.pattern)).size, phases.length);
  assert.ok(phases.every(p => /^[a-f0-9]{6}$/i.test(p.color) && timingCategories[p.phase] === p.label));
  assert.deepEqual(ranges.map(r => r.durationMs), [0, 2000, 10000]);
  assert.ok(ranges.some(r => r.durationMs === initialMs && initialMs > 0));
  assert.equal(timeline.targetHz, 60);
});

test('timeline deadlines distinguish a full budget, a miss and an on-demand task', () => {
  const full=timingWork(10,20,2);
  assert.deepEqual(full,{budgetMs:10,measured:1,ratio:1,overMs:0,late:0,atLimit:1});
  assert.equal(timingWork(12,20,2,true).ratio,.6);
  const late=timingWork(12,20,2);
  assert.deepEqual([late.late,late.overMs,late.ratio],[1,2,1.2]);
  assert.deepEqual(TimingPeak({ratio:late.ratio,limitPercent:100}),{percent:120,marker:100,visible:1,atLimit:1});
  assert.deepEqual(timingWork(50),{budgetMs:0,measured:0,ratio:0,overMs:0,late:0,atLimit:0});
  assert.equal(TimingCost({durationMs:5,spanMs:10,targetMs:20}).perFrameMs,10);
});

test('held peaks include active work but only completed deadlines change counts', () => {
  const count=(ledger,elapsed,age,complete=true)=>timingLedger(ledger,timingWork(elapsed,10),100,age,complete);
  const live=count(emptyLedger,20,0,false);
  assert.deepEqual(live,{samples:0,late:0,worstMsOver:0,peakRatio:2});
  const done=count(count(live,10,50),22,100);
  assert.deepEqual(done,{samples:2,late:1,worstMsOver:12,peakRatio:2.2});
  for(const age of [-.001,100.001])assert.equal(count(done,40,age,false).peakRatio,2.2);
  assert.equal(timingLedger(emptyLedger,timingWork(40,10),0).peakRatio,0);
  assert.deepEqual(timingLedger(live,timingWork(500)),live);
});

test('held, repeated and rewound frames report state advances separately from idle time', () => {
  const tick=(currentSeconds,gapMs)=>TimingAdvance({currentSeconds,previousSeconds:1,gapMs,previousDrawMs:8});
  assert.deepEqual(tick(1.25,20),{fresh:1,advancedSeconds:.25,afterDrawMs:12});
  assert.deepEqual(tick(1,8),{fresh:0,advancedSeconds:0,afterDrawMs:0});
  assert.deepEqual(tick(.5,5),{fresh:0,advancedSeconds:0,afterDrawMs:0});
  const status=overrides=>TimingStatus({targetMs:1000/120,gapTotalMs:100,ready:1,running:1,
    online:1,expired:7,frozen:0,nowMs:103,pendingSinceMs:100,...overrides});
  assert.deepEqual(status(),{targetHz:120,hasFrames:1,showRate:1,measuring:0,expiredSteps:7,delayMs:3});
  assert.equal(status({frozen:1}).delayMs,-1);
  assert.equal(status({ready:0}).measuring,1);
  assert.deepEqual(status({running:0,gapTotalMs:0,online:0,pendingSinceMs:-1}),
    {targetHz:120,hasFrames:0,showRate:0,measuring:0,expiredSteps:0,delayMs:-1});
});

test('worst mode ranks timed jobs by ratio, keeps latest ties, and suppresses live peaks', () => {
  const testJob=(elapsedMs,budgetMs,previousMeasured,previousScore)=>TimingChoice({
    ...timingWork(elapsedMs,budgetMs),intervalMs:-1,elapsedMs,previousMeasured,previousScore});
  assert.deepEqual(testJob(20,10,1,2),{score:2,choose:0});
  assert.equal(testJob(2,1,0,200).choose,1);
  assert.equal(testJob(200,0,1,2).choose,0);
  assert.equal(testJob(200,0,0,199).choose,1);
  assert.equal(timingWindow(2000,10000).peakMs,0);
  assert.equal(timingWindow(0,10000).peakSeconds,10);
  assert.equal(timingWindow(0,0).spanMs,timeline.initialMs);
  assert.ok(timeline.ranges.every(r=>r.durationMs<=timeline.retentionMs));
  assert.ok(Object.values(timeline.stages).every(stage=>timingCategories[stage.category]));
});

test('subphases stay inside parent budgets, overruns stay inside the timing bar', () => {
  const shares=TimingPhases({setupMs:4,graphicsMs:6,wavesMs:1,fieldMs:3,physicsMs:3,networkMs:8,
    elapsedMs:12,recordedMs:11});
  assert.deepEqual(shares,{setup:0,graphics:0,waves:4,solve:1,io:6,other:1});
  assert.equal(TimingSegment({elapsedMs:12,budgetMs:8,phaseMs:6}).percent,50);
  assert.equal(TimingSegment({elapsedMs:12,budgetMs:24,phaseMs:6}).percent,25);
  assert.equal(TimingSegment({elapsedMs:0,budgetMs:0,phaseMs:0}).percent,0);
  const bounds={docked:0,viewWidth:480,viewHeight:300,width:200,height:200,left:278,top:10,stepX:1,stepY:-1};
  assert.deepEqual(TimingPanel(bounds),{x:280,y:0});
  assert.deepEqual(TimingPanel({...bounds,width:800,height:600}),{x:0,y:0});
  const dock={...bounds,docked:1,left:0,top:0,stepX:0,stepY:0};
  assert.deepEqual(TimingPanel(dock),{x:12,y:76});
  assert.deepEqual(TimingPanel({...dock,viewWidth:980,left:20,top:-200}),{x:0,y:90});
});

test('performance cursor keeps the latest stale job out of counts and clips a running task at freeze', () => {
  const sample=endMs=>TimingCursor({nowMs:150,startMs:20,endMs,spanMs:100,live:1});
  assert.equal(sample(50).recent,1);
  assert.equal(sample(150).recent,1);
  assert.deepEqual(sample(49),{ageMs:101,complete:1,active:0,expired:1,recent:0,latest:1});
  const cursor=sample(180);
  assert.equal(cursor.complete,0);
  const job=TimingJob({startMs:20,endMs:180,nowMs:150,running:cursor.active,recordedMs:80,
    otherMs:3,budgetMs:0,measured:0,missed:0,peakRatio:3});
  assert.deepEqual(job,{elapsedMs:130,other:53,showCounts:0,hasMisses:0,peak:0});
});

test('freezing holds the panel while network telemetry continues on its own schedule', () => {
  const tick=(visible,frozen,live)=>TimingRefresh({nowMs:300,paintDueMs:300,sampleDueMs:200,
    refreshMs:500,sampleMs:250,visible,frozen,live});
  assert.deepEqual(tick(1,1,1),{sample:1,paint:0,nextPaintMs:300,nextSampleMs:550,liveBars:0,paintBars:1});
  assert.deepEqual(tick(1,0,1),{sample:1,paint:1,nextPaintMs:800,nextSampleMs:550,liveBars:1,paintBars:0});
  assert.equal(tick(1,0,0).paintBars,1);
  assert.equal(tick(0,0,1).sample,0);
});

test('the first presentation supplies a gap and subsequent advances use the observed span', () => {
  const start={priorFrames:0,priorGapMs:0,priorStates:0,firstMs:100,firstSeconds:1,endMs:100,endSeconds:1,gapMs:15,fresh:1};
  const first=TimingCadence(start);
  assert.deepEqual(first,{frameCount:1,gapTotalMs:15,stateCount:0,spanMs:0,advanceSeconds:0});
  const next=TimingCadence({...start,priorFrames:1,priorGapMs:first.gapTotalMs,endMs:120,endSeconds:1.25,gapMs:20});
  assert.deepEqual(next,{frameCount:2,gapTotalMs:35,stateCount:1,spanMs:20,advanceSeconds:.25});
  assert.deepEqual(TimingScale(timeline),{targetMs:1000/60,stageFloorMs:.1});
  const batch={count:2,stepMs:timeline.stepMs,seconds:-1,waveSpanMs:-1};
  assert.deepEqual(TimingBatch(batch),{steps:2,simulatedMs:20,waveMs:20});
  assert.deepEqual(TimingBatch({...batch,seconds:.031,waveSpanMs:17}),{steps:3,simulatedMs:30,waveMs:17});
  assert.equal(TimingScene({wallMs:5,buildMs:8,sceneMs:3,wildlifeDrawMs:2}).costMs,8);
  assert.equal(TimingCost({durationMs:5,spanMs:0,targetMs:20}).valid,0);
});

test('performance rate separates repeated draws and advancing states, including rewinds', () => {
  const series={frameCount:10,gapTotalMs:250,stateCount:2,spanMs:250,advanceSeconds:.5,online:0};
  assert.deepEqual(TimingRates(series),{fps:40,updates:8,pace:2,ready:1});
  assert.equal(TimingRates({...series,online:1}).pace,1);
  assert.equal(TimingRates({...series,advanceSeconds:-1}).ready,0);
  assert.equal(TimingRates({...series,spanMs:0}).ready,0);
});

test('paired voices share one choice set and swap saved values in both directions', () => {
  const data = new Map();
  const storage = {
    getItem: key => data.get(key),
    setItem: (key,value) => data.set(key,value),
    removeItem: key => data.delete(key),
  };
  const own = widgets.wingVoice.swapWith, wing = 'wingVoice';
  assert.equal(own, 'ownVoice');
  assert.deepEqual(widgets[wing].choices, widgets[own].choices);
  const prefs = preferences(storage);
  const before = [prefs.value(own),prefs.value(wing)];
  assert.notEqual(...before);
  assert.deepEqual(prefs.select(own,before[1]), [wing,own]);
  const loaded = preferences(storage);
  assert.deepEqual([loaded.value(own),loaded.value(wing)], [before[1],before[0]]);
  assert.deepEqual(loaded.select(wing,before[1]), [own,wing]);
  assert.deepEqual([loaded.value(own),loaded.value(wing)], before);
  assert.deepEqual(loaded.select(wing,'invalid'), []);
  for (const {value} of widgets[own].choices) {
    for (const id of [own,wing]) data.set('rumoca.sim.value.'+id,value);
    const restored = preferences(storage);
    assert.equal(restored.value(own),value);
    assert.notEqual(restored.value(wing),value);
    assert.equal(data.get('rumoca.sim.value.'+wing),value);
  }
  loaded.reset();
  assert.equal(data.size,0);
  assert.deepEqual([loaded.value(own),loaded.value(wing)], before);
});

test('speech choices follow available services and the selected mode', () => {
  const services = new Set();
  const prefs = preferences(undefined,new URLSearchParams('speechMode=cpu'),services);
  assert.equal(prefs.value('speechMode'),'recorded');
  for (const id of ['ownVoice','wingVoice']) assert.equal(prefs.enabled(id),false);
  services.add('liveSpeech');
  assert.equal(prefs.value('speechMode'),'cpu');
  for (const mode of ['auto','cpu','recorded','off']) {
    prefs.select('speechMode',mode);
    for (const id of ['ownVoice','wingVoice']) {
      assert.equal(prefs.enabled(id),['auto','cpu'].includes(mode));
      assert.equal(widgets[id].notify,widgets.speechMode.notify);
    }
  }
  services.clear();
  assert.equal(prefs.value('speechMode'),'off');
  prefs.reset();
  assert.equal(prefs.value('speechMode'),'recorded');
});

test('selector cycling wraps past unavailable choices and handles empty renderer lists', () => {
  const next = (current,count,skipped=0)=>ChoiceAdvance({current,count,skipped}).nextChoice;
  assert.equal(next(0,0),0);
  assert.equal(next(0,3),1);
  assert.equal(next(1,1),1);
  assert.equal(next(3,3),1);
  assert.equal(next(2,3,2),2);
});

test('a missing inspection layer changes the effective choice without overwriting it', () => {
  const layers = new Set();
  for (const {value,requiresLayer} of widgets.waveLayer.choices.filter(c=>c.requiresLayer)) {
    const key = 'rumoca.sim.value.waveLayer', saved = new Map([[key,value]]);
    const prefs = preferences({
      getItem:k=>saved.get(k),
      setItem:(k,v)=>saved.set(k,v),
    },undefined,layers);
    assert.equal(prefs.value('waveLayer'),widgets.waveLayer.initialValue);
    assert.equal(prefs.offered('waveLayer',value),false);
    assert.equal(prefs.offered('waveLayer',prefs.value('waveLayer')),true);
    layers.add(requiresLayer);
    assert.equal(prefs.offered('waveLayer',value),true);
    assert.equal(prefs.value('waveLayer'),value);
    layers.clear();
    assert.equal(prefs.value('waveLayer'),widgets.waveLayer.initialValue);
    assert.equal(saved.get(key),value);
    prefs.select('waveLayer','wind');
    assert.equal(prefs.value('waveLayer'),'wind');
    assert.equal(saved.get(key),'wind');
  }
});

test('live telemetry separates the vehicle from the launch and restores the preview on disconnect', t => {
  globalThis.document = {createElement:() => ({})};
  t.after(() => { delete globalThis.document; });
  const title = {textContent:'Model preview', replaceChildren(...nodes) { this.nodes = nodes; }};
  for (const name of ['RDD2','F-16']) {
    const lifetime = new AbortController();
    liveHeading(title, {entity:{name},world:{name:'Survey'},point:{label:'Park'}}, lifetime.signal);
    assert.equal(title.nodes[0],name);
    assert.equal(title.nodes[1].textContent,'Survey · Park');
    title.textContent = 'Live';
    lifetime.abort();
    assert.equal(title.textContent,'Model preview');
  }
});

test('detailed telemetry keeps mode visible independently of position and motors', t => {
  const createElement = () => Object.assign(new EventTarget(),{
    style:{setProperty(){}},setAttribute(){},append(){},remove(){},
  });
  globalThis.document={createElement,querySelector:createElement};
  globalThis.ResizeObserver=class {observe(){} disconnect(){}};
  const lifetime=new AbortController();
  t.after(()=>{lifetime.abort(); delete globalThis.document; delete globalThis.ResizeObserver;});
  const body={position:{x:5,y:6,z:-7},quaternion:{x:0,y:0,z:0,w:1}};
  const nodes=[], header={append:node=>nodes.push(node)};
  const view=instruments({header,placement:{body,point:{},world:{}},signal:lifetime.signal,runtime});
  const telemetry=nodes.find(n=>n.className.endsWith('session-telemetry'));
  view.visible('telemetry',true);
  view.detail('Flight mode   Acro','Front right 2500 RPM');
  view.visible('telemetryPosition',true);
  view.update(0,0);
  assert.equal(telemetry.textContent,'East 5.0 m   North 7.0 m\nUp 6.0 m   HDG  090°  E\nFlight mode   Acro');
  view.visible('telemetryPosition',false);
  view.visible('telemetryMotors',true);
  view.update(1,0);
  assert.equal(telemetry.textContent,'HDG  090°  E\nFlight mode   Acro\nFront right 2500 RPM');
  // A paused reset publishes its own sample before the next scheduled draw.
  view.detail('Flight mode   Auto level','Front right 0 RPM');
  view.update(2,0);
  assert.equal(telemetry.textContent,'HDG  090°  E\nFlight mode   Auto level\nFront right 0 RPM');
  view.detail('Flight mode   Auto level','');
  view.update(2+legend.periodMs,0);
  assert.equal(telemetry.textContent,'HDG  090°  E\nFlight mode   Auto level');
  assert.equal(widgets.telemetryMotors.requiresService,'tachometers');
});

test('session switches, aliases and volume follow the same widget declarations on restore', () => {
  const saved = new Map(), storage = {
    getItem:key=>saved.get(key), setItem:(key,v)=>saved.set(key,v), removeItem:key=>saved.delete(key),
  };
  assert.equal(widgets.graphicsStats.mirrors,'stats');
  assert.equal(widgets.stats.label,widgets.graphicsStats.label);
  assert.equal(preferences(storage).display('stats',true).expandHeader,0);
  assert.ok(!widgets.sound.revealHeader);
  const prefs = preferences(storage);
  for (const id of ['sound','voice','telemetryPosition']) {
    assert.ok(prefs.checked(id));
    prefs.setToggle(id,false);
  }
  for (const id of ['stats','telemetry','telemetryMotors']) {
    assert.equal(prefs.checked(id),false);
    prefs.setToggle(id,true);
  }
  prefs.setToggle('bodyAxes',false);
  for (const value of ['0','28','100']) assert.deepEqual(prefs.select('musicVolume',value),['musicVolume']);
  for (const value of ['','01','-1','101','1.5','+2']) assert.deepEqual(prefs.select('musicVolume',value),[]);
  const restored = preferences(storage);
  assert.equal(restored.value('musicVolume'),'100');
  assert.equal(restored.checked('voice'),false);
  assert.equal(restored.checked('stats'),true);
  assert.equal(restored.checked('telemetry'),true);
  assert.equal(restored.checked('telemetryPosition'),false);
  assert.equal(restored.checked('telemetryMotors'),true);
  assert.equal(restored.checked('sound'),false);
  assert.equal(restored.checked('bodyAxes'),true);
  restored.reset();
  assert.equal(saved.size,0);
  assert.ok(restored.checked('voice') && restored.checked('sound'));
  assert.ok(!restored.checked('stats') && !restored.checked('telemetry'));
  assert.ok(restored.checked('telemetryPosition') && !restored.checked('telemetryMotors'));
  assert.equal(restored.value('musicVolume'),widgets.musicVolume.initialValue);
});

test('HUD choices and pins restore individually and reset to Modelica defaults', () => {
  const entries = new Map();
  const storage = {
    getItem: key => entries.get(key),
    setItem: (key, value) => entries.set(key, value),
    removeItem: key => entries.delete(key),
  };
  const prefs = preferences(storage);
  prefs.select('theme', 'daylight');
  const larger = widgets.scale.choices.at(-1).value;
  prefs.select('scale', larger);
  assert.equal(entries.get('rumoca.gui.theme'), 'daylight');
  assert.equal(entries.get('rumoca.gui.scale'), larger);
  assert.equal(preferences(storage).value('theme'), 'daylight');
  assert.equal(prefs.syncDisplay('rumoca.gui.theme', 'ocean'), true);
  assert.equal(prefs.value('theme'), 'ocean');
  assert.equal(prefs.value('scale'), larger);
  assert.equal(entries.get('rumoca.gui.theme'), 'daylight');
  assert.equal(prefs.syncDisplay(null, null), true);
  assert.equal(prefs.value('scale'), widgets.scale.initialValue);
  prefs.select('sky', 'sunset');
  prefs.select('sky', 'invalid');
  prefs.pin('map');
  const restored = preferences(storage);
  assert.equal(restored.value('sky'), 'sunset');
  assert.equal(restored.pinned('map'), !widgets.map.pinned);
  restored.reset();
  assert.equal(entries.size, 0);
  assert.equal(preferences(storage).value('sky'), widgets.sky.initialValue);
  assert.equal(preferences(undefined).pinned('map'), widgets.map.pinned ?? false);
});

test('the chart keeps images, spawn labels and ownship registered after resize and zoom', () => {
  const points = [[3,-15],[-42,-6.5],[36,34],[-182,105],[31.875,30.25],[16,18]].map(positionENU => ({positionENU}));
  const layer = layers['RumPakStd.Worlds.Ocean.World'];
  const here = points[0].positionENU;
  for (const [w,h] of [[304,200],[250,200],[304,150]]) {
    const {bounds:[x,y,width,height],marks,tags} = mapLayout(points,here,w,h,{layer});
    const expected = ([e,n]) => [x+(e-layer.west)/(layer.east-layer.west)*width, y+(layer.north-n)/(layer.north-layer.south)*height];
    for (const [i,p] of points.entries()) {
      const [u,v] = expected(p.positionENU);
      assert.ok(Math.hypot(u-marks[i][0],v-marks[i][1])<1e-5);
      assert.ok(u>=0 && v>=0 && u<=w && v<=h);
      assert.ok(tags.slice(0,i).every(([a,b]) => Math.hypot(a-tags[i][0],b-tags[i][1])>=style.markerSize));
    }
    assert.deepEqual(marks.at(-1),marks[0]);
    const follow = mapLayout(points,here,w,h,{layer,steps:1,follow:true});
    assert.deepEqual(follow.marks.at(-1), [w/2,h/2]);
    assert.equal(follow.width, Math.round(layer.span/2));
  }
  const grid = mapLayout([],here,240,120);
  assert.equal(grid.bounds,undefined);
  assert.deepEqual(grid.marks,[[120,60]]);
});

test('regional chart imagery follows the same projection under zoom, pan and rotation', () => {
  const layer=layers['RumPakStd.Worlds.PurdueAirport.World'];
  const images=[layer,...layer.backdrops].map(bounds=>({bounds}));
  const view=(east,range,angle=0)=>visibleImages(images,[east,0],range*1852,range*1852,angle)
    .map(({bounds})=>bounds.file);
  assert.deepEqual(view(0,3), ['chart.jpg']);
  assert.deepEqual(view(0,5,Math.PI/4), ['lafayette.jpg','chart.jpg']);
  assert.deepEqual(view(0,10), ['lafayette.jpg','chart.jpg']);
  assert.deepEqual(view(0,20,Math.PI/4), ['lafayette.jpg','chart.jpg']);
  assert.deepEqual(view(30000,3), ['lafayette.jpg']);
  assert.deepEqual(view(30000,20,Math.PI/4), ['midwest.png','lafayette.jpg','chart.jpg']);
  assert.deepEqual(view(0,80,Math.PI/4), ['midwest.png','lafayette.jpg','chart.jpg']);
  assert.deepEqual(view(280000,3), ['midwest.png']);
  assert.deepEqual(view(400000,3), []);
  const map=mapLayout([],[1250,-3200],304,200,{layer,follow:true});
  for(const {bounds} of images){
    const [x,y,w,h]=imageRect(bounds,map.project);
    const point=[x-w*bounds.west/(bounds.east-bounds.west),y+h*bounds.north/(bounds.north-bounds.south)];
    const center=map.project([0,0]);
    assert(Math.hypot(point[0]-center[0],point[1]-center[1])<1e-7);
  }
});

test('fit shows every survey edge, including airports and optional city packs', () => {
  assert.equal(layers['RumPakStd.Worlds.PurdueAirport.World'].east, 12100);
  assert.ok(layers['RumPakCities.Worlds.Indianapolis.World']);
  for (const layer of Object.values(layers)) {
    for (const [w,h] of [[304,200],[180,285]]) {
      const home = [layer.west+1,layer.south+1];
      const fit = mapLayout([],home,w,h,{layer});
      const [x,y,width,height] = fit.bounds;
      assert.ok(x>=0 && y>=0 && x+width<=w && y+height<=h);
      const farther = mapLayout([],home,w,h,{layer,steps:-1});
      assert.equal(farther.bounds[2],width/2);
      assert.equal(mapLayout([],home,w,h,{layer,follow:true}).width,layer.span);
    }
  }
});
test('fit tracks live bodies and only expands to the survey when spawns are shown', () => {
  const layer=layers['RumPakStd.Worlds.PurdueAirport.World'];
  const tracks=[[-2100,195],[-2580,-85],[2250,-185],[2830,120]];
  const points=tracks.map(positionENU=>({positionENU}));
  const view={layer,tracks,spawns:false};
  const chart=()=>mapLayout(points,tracks[0],304,200,view);
  const start=chart();
  assert.equal(start.captions.length,4);
  assert.ok(start.captions.every(Boolean));
  assert.equal(start.width,Math.round(304*(2830+2580)/(304-2*style.inset)));
  tracks[3]=[36000,8000];
  const far=chart();
  for (const position of tracks) {
    const [x,y]=far.project(position);
    assert(x>=style.inset-1 && x<=304-style.inset+1 && y>=style.inset-1 && y<=200-style.inset+1);
  }
  tracks[3]=false;
  assert.equal(chart().captions[3],undefined);
  assert(chart().width<start.width);
  view.spawns=true;
  assert(chart().width>=layer.east-layer.west);
  view.follow=true;
  assert.deepEqual(chart().project(tracks[0]),[152,100]);
});

function trackLabels(tracks, size) {
  return runtime.chartLabels({tracks,size,points:[],own:[0,0],axes:[],names:[]})[2];
}

test('a close pass keeps every callsign separate on the full and compact map', () => {
  const config=formation.tracks;
  const {labelWidth:w,labelHeight:h}=config;
  for (const [width,height] of [[304,200],[188,124],[188,96]]) {
    for (const p of [[15,15],[width/2,height/2]]) {
      const points=Array(contacts.capacity).fill(p);
      const labels=trackLabels(points,[width,height]);
      labels.forEach(([x,y],i)=>{
        assert(x>=w/2 && x<=width-w/2 && y>=h/2 && y<=height-h/2);
        assert(labels.slice(0,i).every(([u,v])=>Math.abs(x-u)>=w || Math.abs(y-v)>=h));
      });
    }
  }
  const hidden=trackLabels([null,[-1,50],[305,100]],[304,200]);
  assert(hidden.every(p=>!p));
});

test('the chart finishes both sides of a clipped row before stopping its label search', () => {
  const tracks = [[97,78],[118,41],[67,56],[101,92],[33,33],[8,31],[161,65],[112,50]];
  const names = trackLabels(tracks,[180,110]);
  assert.deepEqual(names[2],[30,100.5]);
  assert.deepEqual(names[4],[33,9.5]);
});

test('hidden spawn tags leave landmark positions available on the same native fixture', () => {
  const layer = {span:300,west:-150,east:150,south:-100,north:100,
    landmarks:[{east:0,north:0,label:'AB'}]};
  const view = {layer,anchor:{base:1,center:[0,0]}};
  const chart = spawns => mapLayout([{positionENU:[0,-40]}],[80,60],300,200,{...view,spawns});
  assert.deepEqual(chart(true).landmarks,[[150,80]]);
  assert.deepEqual(chart(false).tags,[]);
  assert.deepEqual(chart(false).landmarks,[[150,120]]);
});

test('spawn and landmark labels clear the runway and vehicle on the same native fixture', () => {
  const layer = {
    span:300,west:-150,east:150,south:-100,north:100,
    runways:[{pavement:[-50,20,0,100,8],inset:[0,0],ends:['09','27']}],
    landmarks:[{east:0,north:0,label:'AB'}],
  };
  const view = {layer,anchor:{base:1,center:[0,0]}};
  const chart = mapLayout([{positionENU:[0,0]}],[0,-20],300,200,view);
  assert.deepEqual(chart.tags,[[170,100]]);
  assert.deepEqual(chart.landmarks,[[150,60]]);
});

test('runway overlay resolves displaced ends, dashed centerlines and blocked label candidates', () => {
  const runway={pavement:[-50,20,0,100,8],inset:[5,10],ends:['09','27']};
  const draw=(pixels,compact=false,avoid=[])=>{
    const project=([e,n])=>[150+pixels*e,100-pixels*n];
    const axes=runwayAxes({runways:[runway]},project,pixels);
    const strokes=[],labels=[];
    const paint={
      save(){},restore(){},beginPath(){},strokeText(){},
      setLineDash(pattern){this.pattern=pattern;},
      moveTo(...a){this.a=a;},lineTo(...b){this.b=b;},
      stroke(){strokes.push([this.a,this.b,this.lineWidth,this.strokeStyle,this.pattern]);},
      fillText(...text){labels.push(text);},
    };
    paintRunways(paint,axes,300,200,avoid,compact);
    return {strokes,labels};
  };
  const {strokes,labels}=draw(1,false,[[105,94]]);
  assert.deepEqual(strokes[1],[[105,80],[105-style.extension,80],1.5,'#'+style.approach,[5,4]]);
  assert.deepEqual(strokes[3],[[190,80],[190+style.extension,80],1.5,'#'+style.approach,[5,4]]);
  assert.deepEqual(strokes[4],[[100,80],[200,80],11,'#'+style.runwayOutline,[]]);
  assert.deepEqual(strokes[7],[[105,80],[190,80],1.5,'#'+style.runwayCenter,[5,4]]);
  assert.deepEqual(strokes[9],[[105,76],[105,84],2,'#'+style.runwayThreshold,[]]);
  assert.deepEqual(labels,[['09',105,66],['27',190,94]]);
  assert.deepEqual(draw(1,true).labels,[['09',105,96],['27',190,96]]);
  const distant=draw(.25);
  assert.equal(distant.strokes.length,11);
  assert.deepEqual(distant.labels,[]);
});

test('chart canvas rounds fractional display pixels and limits the backing resolution', () => {
  assert.deepEqual(OverlayDensity({inspection:0,width:301,height:201,density:1.5}),{ratio:1.5,columns:452,rows:302});
  assert.deepEqual(OverlayDensity({inspection:0,width:301,height:201,density:4}),{ratio:3,columns:903,rows:603});
});

test('chart gestures distinguish taps, wheel stops and accumulated two-finger travel', () => {
  assert.deepEqual(MapGesture({dx:3,dy:4,wheel:0}),{dragged:0,step:0});
  assert.deepEqual(MapGesture({dx:3,dy:4.1,wheel:-120}),{dragged:1,step:-1});
  const pinch = (span,reference) => MapPinch({ax:10,ay:30,bx:10+span,by:30,reference});
  const first = pinch(100,0);
  assert.deepEqual(first,{x:60,y:30,step:0,baseline:100});
  const partial = pinch(150,first.baseline);
  assert.equal(partial.step,0);
  assert.equal(partial.baseline,first.baseline);
  const next = pinch(200,partial.baseline);
  assert.equal(next.step,1);
  assert.equal(pinch(100,next.baseline).step,-1);
  assert.equal(pinch(0,next.baseline).step,0);
});

test('chart drag and pinch keep survey coordinates fixed as the vehicle moves', () => {
  const view = {follow:true,steps:1};
  const map = here => mapLayout([],here,300,200,view);
  const home = [21,48];
  moveChart(view,map(home),[150,100],[180,80],0);
  const panned = map([98,112]);
  assert.equal(view.follow,false);
  assert.deepEqual(panned.project(home),[180,80]);
  moveChart(view,panned,[180,80],[100,30],1);
  const enlarged = map([50,72]);
  assert.equal(enlarged.scale * 2,panned.scale);
  const [x,y] = enlarged.project(home);
  assert.ok(Math.hypot(x-100,y-30)<1e-8);
  for (const chart of [panned,enlarged]) {
    const pt = [81.123,39.6];
    const back = chart.unproject(chart.project(pt));
    assert(pt.every((x,i) => Math.abs(x-back[i]) < 1e-9));
  }
  moveChart(view,enlarged,[100,30],[100,30],100);
  assert.equal(view.steps,style.zoomSteps);
});

test('a launch can specify validated presentation choices without changing stored settings', () => {
  const saved = new Map([['rumoca.sim.value.quality','high']]);
  const store = {getItem:id=>saved.get(id),setItem:(id,value)=>saved.set(id,value)};
  const first = preferences(store,new URLSearchParams('quality=low&speechMode=recorded&speed=2'));
  assert.equal(first.value('quality'),'low');
  assert.equal(first.value('speechMode'),'recorded');
  assert.equal(first.value('speed'),'1');
  assert.equal(preferences(store,new URLSearchParams('quality=unknown')).value('quality'),'high');
  assert.equal(saved.size,1);
});

test('startup reports completed barriers and whole seconds across an aircraft roster',()=>{
  assert.equal(startup.phases[readyStep],'Running');
  assert.equal(readyStep,6);
  const sample=completed=>LoadProgress({elapsed:3481,sessions:4,barriers:readyStep,completed});
  assert.deepEqual(sample(14),{seconds:3,limit:24,progress:14});
  assert.equal(sample(-1).progress,0);
  assert.equal(sample(25).progress,24);
});
