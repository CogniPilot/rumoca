import {sceneKit as T} from '../../frames.mjs';
import {acceptsSceneKey} from '../../presentation-system.mjs';
import {ExhaustHeat,PanelPointer} from '../../generated/flight.mjs';
import {deckShortcuts,keyBank,PanelGesture,radio as teamRadio} from '../../gui-f16-deck.mjs';
import {mountCockpitDisplays} from './flight-displays.mjs';
import {mountFlightEffects} from './flight-effects.mjs';
import {mountJetHeat} from './flight-heat.mjs';
import {deckLights, mountFlightLights} from './flight-lights.mjs';

import {aircraftPanel,mountCassette} from './flight-panel.mjs';

export function mountDeckKeys(target, active, activate, reset, signal) {
  target.addEventListener('keydown',event=>{
    if (event.defaultPrevented || event.repeat || !acceptsSceneKey(event)) return;
    if (reset && event.code==='Home' && !event.shiftKey) { event.preventDefault(); reset(); }
    if (!active()) return;
    const key = deckShortcuts.find(k=>k.code===event.code && k.shift===event.shiftKey);
    if (key) { event.preventDefault(); activate(key.button); }
  },{signal});
}

export function mountFlightDeck({body,radio,scene,camera,canvas,pilot,displays,signal,reset,redraw,tune,cockpitLights}) {
  const {lamp, flood} = cockpitLights ?? deckLights(scene, signal);
  const hint=document.createElement('output');
  hint.style.cssText='position:fixed;z-index:40;pointer-events:none;background:#0d202ef0;color:white;padding:8px 14px;border-bottom:2px solid #4bddff;font:15px system-ui';
  hint.hidden=true;
  document.body.append(hint);
  signal.addEventListener('abort',()=>{
    hint.remove();
    lamp.intensity = flood.intensity = 0;
  },{once:true});
  const ray=new T.Raycaster(),point=new T.Vector2();
  const {targets,slots}=displays.parts;
  const cassette=mountCassette(body,radio,targets,slots,signal);
  for(const panel of displays.consoles)if(panel)targets.push(panel.mesh);
  let api,active=false,down,hover=0,pressed=0,changed=true;
  aircraftPanel(displays.read,signal).then(panel=>{
    if(!signal.aborted){api=panel;displays.visor=panel.visor;redraw();}
  }).catch(error=>{if(!signal.aborted)console.error('Flight displays',error);});
  function update(){
    changed=true;
    redraw();
  }
  function pick(event) {
    hint.hidden=true;
    if(!active)return 0;
    const {left:canvasX,top:canvasY,width,height}=canvas.getBoundingClientRect();
    const {clientX,clientY}=event;
    const {rayX,rayY,left,top}=PanelPointer({clientX,clientY,canvasX,canvasY,width,height,
      viewportWidth:innerWidth,viewportHeight:innerHeight});
    point.set(rayX,rayY);
    camera.updateMatrixWorld();
    ray.setFromCamera(point,camera);
    ray.layers.mask=camera.layers.mask;
    const [hit]=ray.intersectObjects(targets,false);
    if(!hit)return 0;
    const consoleId=displays.consoles.findIndex(p=>p?.mesh===hit.object);
    const id=slots.get(hit.object)??api.consoleKey(consoleId,hit.uv?.y);
    if(!id)return 0;
    hint.textContent=cassette?.hint(id)??api.hint(id);
    hint.style.left=left+'px';
    hint.style.top=top+'px';
    hint.hidden=false;
    return id;
  }
  function activate(id){
    if(!api||!id)return;
    if(cassette?.activate(id)){update();return;}
    const code=api.activate(id);
    if(code)pilot.toggle(code);
    update();
  }
  canvas.addEventListener('pointermove',e=>{
    if(e.buttons)return;
    const next=pick(e);
    if(next!==hover){hover=next;update();}
  },{signal});
  let held;
  function release(){
    if(!held)return;
    pilot.toggle(held,false);
    held=undefined;
    return true;
  }
  function clear(){
    release();
    hint.hidden=true;
    hover=pressed=0;
    down=null;
  }
  function cancel(){
    clear();
    update();
  }
  addEventListener('blur',cancel,{signal});
  signal.addEventListener('abort',release,{once:true});
  canvas.addEventListener('lostpointercapture',()=>{if(held)cancel();},{signal});
  canvas.addEventListener('pointerleave',cancel,{signal});
  canvas.addEventListener('pointercancel',cancel,{signal});
  canvas.addEventListener('pointerdown',e=>{
    if(!active||down||e.button!==0)return;
    down=e;
    pressed=pick(e);
    held=pressed && api?.hold(pressed);
    if(held){
      canvas.setPointerCapture(e.pointerId);
      pilot.toggle(held,true);
    }
    if(pressed)update();
  },{signal});
  canvas.addEventListener('pointerup',e=>{
    if(!down||e.pointerId!==down.pointerId)return;
    const id=pressed;
    pressed=0;
    const wasHeld=!!release();
    if(id){
      const {selected}=PanelGesture({pressed:id,hit:wasHeld?0:pick(e),held:Number(wasHeld),
        startX:down.clientX,startY:down.clientY,endX:e.clientX,endY:e.clientY,tapRadius:keyBank.tapRadius});
      if(selected)activate(selected);
      else update();
    }
    down=null;
  },{signal});
  mountDeckKeys(window,()=>active,activate,reset,signal);
  return (webgl=true)=>{
    const state=displays.draw(camera,api,hover,pressed,webgl && !T.native,changed);
    active=Boolean(state);
    if(!active)clear();
    if(api){
      cassette?.draw(api,pressed);
      tune?.(api.channel(teamRadio.receiver));
    }
    changed=false;
    lamp.position.copy(camera.position);
    camera.getWorldDirection(lamp.target.position).add(camera.position);
    lamp.intensity=state?.lamp??0;
    flood.position.copy(camera.position);
    flood.intensity=state?.flood??0;
  };
}

export function connectFlightDeck({radio,placement,scene,camera,canvas,renderer,read,signal,tapKey,redraw,cockpitLights,viewport}) {
  const {body,world} = placement;
  const pilot={toggle:tapKey};
  const displays = mountCockpitDisplays(body, body, read, signal, scene, renderer,
    {value:'high'}, {world, redraw, layer:0, viewport, district:placement.district});
  placement.displayPass=displays.displayPass;
  placement.visor=()=>displays.visor;
  signal.addEventListener('abort',()=>{
    delete placement.visor;
    delete placement.displayPass;
  },{once:true});
  const deck = mountFlightDeck({body,radio,scene,camera,canvas,pilot,displays,signal,redraw,cockpitLights,tune:placement.matchAudio?.tune});
  const effects = mountFlightEffects(scene,body,signal,read,placement.entity.id);
  const lights = mountFlightLights(body,body.getObjectByName('NoseGearDoor'),read,signal,placement.entity.id);
  const heat = mountJetHeat(body,signal);
  return (time,webgl) => {
    effects(camera,time);
    lights();
    deck(webgl);
    const exhaust=ExhaustHeat({crashTime:read('crashTime')??0,jetIntensity:read('jetIntensity')??0});
    return heat(camera,time,exhaust.heat);
  };
}
