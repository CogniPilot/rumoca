import actions from '../../gui-actions.mjs';
import {FlightPad,pilotInputs as input,pilotLabels,pilotReadouts} from '../../gui-f16-deck.mjs';
import {mountWheelBrakes} from './flight-controls.mjs';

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
  const power = stick(pilotLabels.powerStick,[input.yaw.key,input.yaw.negativeKey,input.throttle.key,input.throttle.negativeKey],analog,signal);
  const control = stick(pilotLabels.controlStick,[input.roll.key,input.roll.negativeKey,input.pitch.key,input.pitch.negativeKey],analog,signal);
  const buttons = document.createElement('div');
  function button(label, onClick) {
    const element = document.createElement('button');
    element.type = 'button';
    element.textContent = label;
    element.addEventListener('click',onClick,{signal});
    buttons.append(element);
    return element;
  }
  const engine = pilot.hasEngine && button(pilotLabels.engine,()=>pilot.toggle(input.engine.key));
  const park = pilot.hasBrake && button(pilotLabels.park,()=>pilot.toggle(input.brakes.latch));
  const gear = button(pilotReadouts.landingGearExtension.label,()=>pilot.toggle(input.gear.key));
  const flaps = button(pilotLabels.flaps,()=>pilot.toggle(input.alternateFlaps.key));
  button(actions.cycleCamera.shortcut,()=>camera.cycle(1));
  button(actions.pause.shortcut,()=>document.getElementById('play').click());
  const releaseBrake = mountWheelBrakes(buttons,pilot,signal,true);
  root.append(power.pad,buttons,control.pad);
  document.body.append(root);
  const reset = () => { power.clear(); control.clear(); releaseBrake?.(); };
  const observer = new MutationObserver(reset);
  observer.observe(document.getElementById('vehiclePanel'),{attributes:true,attributeFilter:['hidden']});
  signal.addEventListener('abort',()=>{observer.disconnect();root.remove();},{once:true});
  return {reset, update() {
    for (const [key,active] of [[engine,!pilot.engineOff],[park,pilot.parked],
      [gear,pilot.gearDown],[flaps,pilot.alternateFlaps]]) {
      if (key) key.setAttribute('aria-pressed',String(active));
    }
    if (hud.paused) reset();
  }};
}
