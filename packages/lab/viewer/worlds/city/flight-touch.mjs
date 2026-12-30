import {FlightPad,pilotInputs as input} from '../../gui-f16-deck.mjs';

function stick(label, codes, analog, signal) {
  const pad = document.createElement('div');
  pad.className = 'flight-stick';
  pad.setAttribute('aria-label', label);
  pad.setAttribute('role','group');
  const thumb = document.createElement('span');
  pad.append(thumb, label);
  let pointer;
  function clear() {
    pointer = undefined;
    for (const code of codes) analog.delete(code);
    thumb.style.transform = '';
  }
  function move(event) {
    if (event.pointerId !== pointer) return;
    const {left, top, width} = pad.getBoundingClientRect();
    const {thumbX,thumbY,west,east,north,south} = FlightPad({
      pointerX:event.clientX,pointerY:event.clientY,left,top,width});
    thumb.style.transform = `translate(${thumbX}px,${thumbY}px)`;
    [west,east,north,south].forEach((pressure,i) => analog.set(codes[i],pressure));
  }
  pad.addEventListener('pointerdown', event => {
    if (pointer !== undefined) return;
    pointer = event.pointerId;
    pad.setPointerCapture(pointer);
    move(event);
  },{signal});
  pad.addEventListener('pointermove',move,{signal});
  for (const name of ['pointerup','lostpointercapture','pointercancel']) {
    pad.addEventListener(name,event => { if (event.pointerId === pointer) clear(); },{signal});
  }
  window.addEventListener('blur',clear,{signal});
  return {pad,clear};
}

export function flightTouch(pilot, analog, camera, hud) {
  const {signal} = hud;
  const root = document.createElement('section');
  root.className = 'flight-touch';
  const power = stick('Throttle / yaw',[input.yaw.key,input.yaw.negativeKey,input.throttle.key,input.throttle.negativeKey],analog,signal);
  const control = stick('Pitch / roll',[input.roll.key,input.roll.negativeKey,input.pitch.key,input.pitch.negativeKey],analog,signal);
  const buttons = document.createElement('div');
  function button(label, onClick) {
    const element = document.createElement('button');
    element.type = 'button';
    element.textContent = label;
    element.addEventListener('click',onClick,{signal});
    buttons.append(element);
    return element;
  }
  const engine = button('Engine',()=>pilot.toggle(input.engine.key));
  const park = button('Park',()=>pilot.toggle(input.brakes.latch));
  const gear = button('Gear',()=>pilot.toggle(input.gear.key));
  const flaps = button('Alt flaps',()=>pilot.toggle(input.alternateFlaps.key));
  button('View',()=>camera.cycle(1));
  button('Pause',()=>document.getElementById('play').click());
  const brake = button('Brake',()=>{});
  function hold(held) {
    pilot.holdBrake(held);
    brake.setAttribute('aria-pressed',String(held));
  }
  brake.addEventListener('pointerdown',event=>{
    brake.setPointerCapture(event.pointerId);
    hold(true);
  },{signal});
  for(const name of ['pointerup','lostpointercapture','pointercancel']){
    brake.addEventListener(name,()=>hold(false),{signal});
  }
  window.addEventListener('blur',()=>hold(false),{signal});
  root.append(power.pad,buttons,control.pad);
  document.body.append(root);
  const reset = () => { power.clear(); control.clear(); hold(false); };
  const observer = new MutationObserver(reset);
  observer.observe(document.getElementById('vehiclePanel'),{attributes:true,attributeFilter:['hidden']});
  signal.addEventListener('abort',()=>{observer.disconnect();root.remove();},{once:true});
  return {reset, update() {
    for (const [key,active] of [[engine,!pilot.engineOff],[park,pilot.parked],
      [gear,pilot.gearDown],[flaps,pilot.alternateFlaps]]) {
      key.setAttribute('aria-pressed',String(active));
    }
    if (hud.paused) reset();
  }};
}
