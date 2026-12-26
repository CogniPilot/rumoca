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
    const x = (event.clientX-left-width/2)/(width*.37);
    const y = (event.clientY-top-width/2)/(width*.37);
    const length = Math.max(1,Math.hypot(x,y));
    thumb.style.transform = `translate(${x/length*width*.37}px,${y/length*width*.37}px)`;
    [-x,x,-y,y].forEach((v,i) => analog.set(codes[i],Math.max(0,(v/length-.1)/.9)));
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
  const power = stick('Throttle / yaw',['KeyA','KeyD','KeyW','KeyS'],analog,signal);
  const control = stick('Pitch / roll',['ArrowLeft','ArrowRight','ArrowUp','ArrowDown'],analog,signal);
  const buttons = document.createElement('div');
  function button(label, onClick) {
    const element = document.createElement('button');
    element.type = 'button';
    element.textContent = label;
    element.addEventListener('click',onClick,{signal});
    buttons.append(element);
    return element;
  }
  const engine = button('Engine',()=>pilot.toggle('KeyE'));
  const park = button('Park',()=>pilot.toggle('KeyB'));
  const gear = button('Gear',()=>pilot.toggle('KeyG'));
  const flaps = button('Alt flaps',()=>pilot.toggle('KeyF'));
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
