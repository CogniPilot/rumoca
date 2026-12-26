import actions from '../../gui-actions.json' with {type:'json'};
import {flightTrim,trimInputs} from './flight-trim.mjs';

const required = ['throttle', 'aileronCommand', 'elevatorCommand', 'rudderCommand', 'flapCommand', 'gearCommand'];

export function flightInputs(variables) {
  return [...required, ...['canopyCommand', 'brakeCommand', 'speedBrakeCommand', 'sasCommand',
    'autopilotCommand', 'towerRequest', 'exteriorLightCommand', 'engineCutoffCommand',
    'positionLightCommand', 'strobeCommand', 'recognitionCommand', ...trimInputs].filter(name =>
    variables.some(variable => variable.name === name && variable.causality === 'input'))];
}

const keys = [
  ['W / S', 'Increase or decrease throttle'],
  ['↑ / ↓', 'Pitch down or up'],
  ['← / →', 'Bank left or right'],
  ['A / D', 'Rudder left or right'],
  ['F', 'Alternate flaps · normal / extend'],
  ['G', 'Toggle landing gear'],
  [actions.cycleCamera.key.slice(3), actions.cycleCamera.label],
  ['Home', 'Reset camera view'],
  ['I', 'Right display · Map / ILS'],
  ['J', 'Cockpit flashlight'],
  [actions.pause.key.slice(3), actions.pause.label + ' / ' + actions.pause.activeLabel],
];

export function flightControls(variables, pressed, mountKeys, launchThrottle, {parked = false} = {}) {
  const names = flightInputs(variables);
  const commands = Float64Array.from(names, name => {
    const input = variables.find(variable => variable.name === name && variable.causality === 'input');
    if (!input || !Number.isFinite(input.start?.[0])) throw new Error('Missing flight input or start value for ' + name);
    return input.start[0];
  });
  if (Number.isFinite(launchThrottle)) commands[0] = launchThrottle;

  const neutralPitch = commands[2];
  const trim = flightTrim(names,commands);
  const radians = Math.PI / 180;
  const canopy = names.indexOf('canopyCommand');
  const brake = names.indexOf('brakeCommand');
  const speedBrake = names.indexOf('speedBrakeCommand');
  const sas = names.indexOf('sasCommand');
  const autopilot = names.indexOf('autopilotCommand');
  const tower = names.indexOf('towerRequest');
  const lights = names.indexOf('exteriorLightCommand');
  const engineCutoff = names.indexOf('engineCutoffCommand');
  let parking = parked;
  if (parked && engineCutoff >= 0) commands[engineCutoff] = 1;
  if (parked && brake >= 0) commands[brake] = 1;
  const initial = commands.slice();
  const modes = sas < 0 ? [] : ['Off', 'SAS'];
  let mode = commands[sas] ? 'SAS' : 'Off';
  let brakeHeld = false;
  function setMode(value) {
    if (!modes.includes(value)) return;
    mode = value;
    commands[sas] = value === 'Off' ? 0 : 1;
    if (autopilot >= 0 && value !== 'SAS') commands[autopilot] = 0;
  }
  mountKeys([...keys, ...(trim ? [
    ['Shift + ↑ / ↓','Trim pitch down or up'],['Shift + ← / →','Trim roll left or right'],
    ['Shift + A / D','Trim yaw left or right'],['Shift + Home','Reset trim'],
  ] : []), ...(canopy >= 0 ? [['C', 'Toggle canopy']] : []),
    ...(brake >= 0 ? [['Space', 'Hold speed brakes and wheel brakes'], ['B', 'Toggle parking brake']] : []),
    ...(sas >= 0 ? [['X', 'Toggle stability augmentation']] : []),
    ...(autopilot >= 0 ? [['K', 'Toggle heading and altitude hold']] : []),
    ...(tower >= 0 ? [['T', 'Contact Lafayette Tower']] : []),
    ...(lights >= 0 ? [['L', 'Toggle exterior lights']] : []),
    ...(engineCutoff >= 0 ? [['E', 'Start or stop engine']] : [])]);
  return {
    modes,trim,
    reset() {
      commands.set(initial);
      parking = parked;
      mode = commands[sas] ? 'SAS' : 'Off';
      brakeHeld = false;
    },
    lightSetting(name, value) {
      const offset = names.indexOf(name);
      if (offset < 0) return;
      if (value !== undefined) commands[offset] = value;
      return commands[offset];
    },
    hasBrake: brake >= 0,
    get throttle() { return commands[0]; },
    get gearDown() { return commands[5] > 0; },
    get alternateFlaps() { return commands[4] > 0; },
    get parked() { return parking; },
    get engineOff() { return commands[engineCutoff] > 0; },
    get brakesApplied() { return brake >= 0 && commands[brake] > 0; },
    holdBrake(held) {
      brakeHeld = held;
    },
    hasAutopilot: autopilot >= 0,
    hasTower: tower >= 0,
    get autopilot() { return autopilot >= 0 && commands[autopilot] !== 0; },
    get mode() { return mode; },
    setMode,
    toggle(code) {
      if (code === 'KeyB' && brake >= 0) parking = !parking;
      if (code === 'KeyF') commands[4] = 1 - commands[4];
      if (code === 'KeyG') commands[5] = 1 - commands[5];
      if (code === 'KeyC' && canopy >= 0) commands[canopy] = 1 - commands[canopy];
      if (code === 'KeyX') setMode(mode === 'Off' ? 'SAS' : 'Off');
      if (code === 'KeyK' && autopilot >= 0 && mode === 'SAS') commands[autopilot] = 1 - commands[autopilot];
      if (code === 'KeyT' && tower >= 0) commands[tower]++;
      if (code === 'KeyL' && lights >= 0) commands[lights] = 1 - commands[lights];
      if (code === 'KeyE' && engineCutoff >= 0) commands[engineCutoff] = 1 - commands[engineCutoff];
    },
    step(dt) {
      commands[0] = this.engineOff ? 0 : Math.max(0, Math.min(1, commands[0] + .25 * dt * (pressed('KeyW') - pressed('KeyS'))));
      // The Stevens–Lewis positive aileron convention produces left roll.
      commands[1] = 10 * radians * (pressed('ArrowLeft') - pressed('ArrowRight'));
      commands[2] = neutralPitch + 8 * radians * (pressed('ArrowUp') - pressed('ArrowDown'));
      commands[3] = 8 * radians * (pressed('KeyA') - pressed('KeyD'));
      const braking = brakeHeld || pressed('Space');
      if (brake >= 0) commands[brake] = Number(parking || braking);
      if (speedBrake >= 0) commands[speedBrake] = Number(braking);
      return commands;
    },
    status(extension,angle,mainLoad,leadingEdge) {
      const flaps = Math.round(20*(extension ?? 0))+'°';
      return 'Throttle ' + Math.round(100 * commands[0]) + '% · Gear ' + (commands[5] ? 'down' : 'up')
        + (this.alternateFlaps ? ' · ALT FLAPS EXT ' : ' · Flaps auto ') + flaps
        + (Number.isFinite(leadingEdge) ? ' · LEF '+Math.round(leadingEdge/radians)+'°' : '')
        + (angle > .01 ? ' · Speed brakes ' + Math.round(angle/radians) + '°' : '')
        + (parking ? ' · Parking brake (B)' : brake >= 0 && commands[brake] > 0 ? (mainLoad > 0 ? ' · Wheel brakes' : ' · Wheels unloaded') : '')
        + (engineCutoff >= 0 && commands[engineCutoff] > 0 ? ' · Engine off (E)' : '')
        + (sas >= 0 ? ' · Flight control ' + mode : '') + (trim?.status() ?? '');
    },
  };
}

export function mountWheelBrakes(controls, pilot, signal) {
  if (!pilot.hasBrake) return;
  const button = document.createElement('button');
  button.type = 'button';
  button.id = 'flightWheelBrakes';
  button.textContent = 'Hold brakes';
  button.setAttribute('aria-keyshortcuts', 'Space');
  button.style.touchAction = 'none';
  button.style.userSelect = 'none';
  function hold(pressed) {
    pilot.holdBrake(pressed);
    button.setAttribute('aria-pressed', String(pressed));
    button.textContent = pressed ? 'Brakes applied' : 'Hold brakes';
  }
  hold(false);
  button.addEventListener('pointerdown', event => {
    if (!event.isPrimary || event.button !== 0) return;
    button.setPointerCapture(event.pointerId);
    hold(true);
  }, {signal});
  for (const event of ['pointerup', 'pointercancel', 'lostpointercapture', 'blur']) {
    button.addEventListener(event, () => hold(false), {signal});
  }
  addEventListener('blur', () => hold(false), {signal});
  controls.insertBefore(button, controls.querySelector('#cityKeys'));
  return () => hold(false);
}

export function mountFlightMode(controls, pilot, redraw) {
  if (!pilot.modes.length) return;
  const label = document.createElement('label');
  label.textContent = 'Flight control';
  const select = document.createElement('select');
  for (const mode of pilot.modes) select.add(new Option(mode, mode));
  select.value = pilot.mode;
  select.addEventListener('change', () => {
    pilot.setMode(select.value);
    redraw();
  });
  label.append(select);
  controls.insertBefore(label, controls.querySelector('#cityKeys'));
  function action(text, code) {
    const button = document.createElement('button');
    button.type = 'button';
    button.textContent = text;
    button.addEventListener('click', () => { pilot.toggle(code); redraw(); });
    controls.insertBefore(button, controls.querySelector('#cityKeys'));
    return button;
  }
  const engine = action('Start engine', 'KeyE');
  const parking = pilot.hasBrake && action('Release parking brake', 'KeyB');
  const hold = pilot.hasAutopilot && action('Heading and altitude hold', 'KeyK');
  if (pilot.hasTower) action('Contact Lafayette Tower', 'KeyT');
  const updateTrim = pilot.trim?.mount(controls);
  return engaged => {
    updateTrim?.();
    select.value = pilot.mode;
    engine.textContent = pilot.engineOff ? 'Start engine' : 'Stop engine';
    if (parking) parking.textContent = pilot.parked ? 'Release parking brake' : 'Set parking brake';
    if (hold) {
      hold.disabled = pilot.mode !== 'SAS';
      hold.setAttribute('aria-pressed', String(pilot.autopilot));
      hold.textContent = 'Heading and altitude hold' + (pilot.autopilot ? (engaged ? ' · Active' : ' · Armed') : '');
    }
  };
}
