import {AxisCommand, BoatReadout, oceanLegend, directButtons, KeyResponse, ModifierGain, ReadoutScale, stickLayouts} from './gui-actions.mjs';

export function boatReadout(rpm,speed,starter){
  const gauge=BoatReadout({rpm,speed,starter});
  const {starting,engineUnit,speedUnit,speedPrecision}=oceanLegend;
  return gauge.starting?starting:gauge.revolutions+' '+engineUnit+' · '+gauge.knots.toFixed(speedPrecision)+' '+speedUnit;
}

export function preferredKeyboardLayout(){
  try{return localStorage.getItem('ocean-key-layout')==='mode2'?'mode2':'wasd';}
  catch{return 'wasd';}
}

export function saveKeyboardLayout(layout){
  try{localStorage.setItem('ocean-key-layout',layout);}catch{}
}

const fallback=stickLayouts.get('');
const axes=new Set(Object.values(fallback.axes).flat());

export function keyboardAxisKey(code,layout,kind){
  const profile=stickLayouts.get(kind)??fallback;
  const mapping=layout==='wasd'?profile.wasd:profile.mode2;
  return Object.hasOwn(mapping,code)?mapping[code]:undefined;
}

export function controlGain({fast,fine}){
  return ModifierGain({fast:Number(!!fast),fine:Number(!!fine)}).gain;
}

export function keyboardSticks(){
  const held=new Set(),levels=new Map();
  let stamp;
  function advance(now){
    for(const [key,previous] of levels){
      const {pressure}=KeyResponse({now,stamp,held:Number(held.has(key)),previous});
      if(pressure)levels.set(key,pressure);else levels.delete(key);
    }
    stamp=now;
  }
  return {advance,
    press(key,now){
      if(held.has(key)||(!axes.has(key)&&!directButtons.has(key)))return;
      advance(now);
      held.add(key);
      levels.set(key,KeyResponse({now,stamp,held:1,previous:levels.get(key)??0}).onPress);
    },
    release(key,now){advance(now);held.delete(key);},
    get active(){return levels.size>0;},
    get(key){return directButtons.has(key)?Number(held.has(key)):levels.get(key)??0;},
    clear(){held.clear();levels.clear();stamp=undefined;}
  };
}

export function pilotSticks(axis,kind){
  const {throttle,yaw,pitch,roll}=(stickLayouts.get(kind)??fallback).axes;
  return {throttle:axis(...throttle),yaw:axis(...yaw),pitch:axis(...pitch),roll:axis(...roll)};
}

// Keep DOM key codes at the boundary. Input order, key pairs, latch behavior
// and the units used for readouts belong to the selected Controls model.
function keyName(code) {
  const aliases={ArrowLeft:'←',ArrowRight:'→',ArrowUp:'↑',ArrowDown:'↓',ShiftLeft:'Shift',ShiftRight:'Shift'};
  return aliases[code] ?? code.replace(/^Key/,'');
}

function keyPair({key,negativeKey,alternate,negativeAlternate}) {
  const pair=(a,b)=>[a,b].filter(Boolean).map(keyName).join(' ');
  return [...new Set([pair(negativeKey,key),pair(negativeAlternate,alternate)].filter(Boolean))].join(' or ');
}

export function driverControls(profile, pressed) {
  if(!Array.isArray(profile?.controls) || !profile.readouts)throw Error('The model has no compiled driver panel.');
  const {controls,readouts}=profile;
  const codes=new Set(), toggles=new Map(), active=new Set();
  const names=controls.map(control=>control.id);
  if(!names.length || new Set(names).size!==names.length)throw Error('Driver inputs must be distinct.');
  for(const control of controls){
    const {gesture,key,alternate,negativeKey,negativeAlternate}=control;
    if(!['hold','axis','toggle'].includes(gesture))throw Error('Unsupported driver control '+gesture);
    for(const code of [key,alternate,negativeKey,negativeAlternate].filter(Boolean)){
      if(codes.has(code))throw Error('Duplicate driver key '+code);
      codes.add(code);
      if(gesture==='toggle')toggles.set(code,control);
    }
  }
  const neutral=Float64Array.from(controls,control=>control.neutral);
  const commands=neutral.slice();
  return {
    names,neutral,codes,
    keys:controls.map(control=>[keyPair(control),control.label]),
    hint:controls.map(({key,negativeKey,label})=>[negativeKey,key].filter(Boolean).map(keyName).join('/')+' '+label).join(' · '),
    toggle(code){
      const control=toggles.get(code);
      if(control&&!active.delete(control))active.add(control);
    },
    get activeLabel(){return [...active].map(control=>control.activeLabel).join(' · ');},
    sample(){
      for(const [i,control] of controls.entries()){
        const {key,alternate,negativeKey,negativeAlternate,gesture,gain}=control;
        const positive=gesture==='toggle'?Number(active.has(control)):pressed(key,alternate);
        const negative=gesture==='axis'?pressed(negativeKey,negativeAlternate):0;
        commands[i]=AxisCommand({positive,negative,neutral:neutral[i],gain}).value;
      }
      return commands;
    },
    format(name,value){
      const output=readouts[name];
      if(!output?.label)return;
      const {label,unit,precision,factor}=output;
      return [label,ReadoutScale({sampleValue:value,factor}).reading.toFixed(precision),unit].filter(Boolean).join(' ');
    }
  };
}
