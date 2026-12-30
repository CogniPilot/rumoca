import assert from 'node:assert/strict';
import test from 'node:test';
import {readFile} from 'node:fs/promises';
import {join} from 'node:path';
import {pathToFileURL} from 'node:url';
import {buildScene} from '../build-weather-runtime.mjs';
import {bindGamepad,readPad} from '../viewer/session-gamepad.mjs';
import widgets, {legend,serviceAvailable} from '../viewer/gui-actions.mjs';
import {transmitterPads} from '../viewer/session-controls.mjs';

test('the same connected services gate menu groups, keyboard hints and shortcuts', () => {
  const services = new Set();
  const offered = id => serviceAvailable(widgets[id].requiresService,services);
  assert.ok(offered('controls'));
  services.add('previewClock');
  assert.ok(offered('pause'));
  for (const id of ['respawn','speed','cycleCamera','resetCamera']) assert.ok(!offered(id),id);
  services.delete('previewClock');
  assert.ok(!offered('pause'));
  services.add('session');
  for (const id of ['pause','respawn','speed']) assert.ok(offered(id),id);
  services.add('camera');
  assert.ok(offered('cycleCamera') && offered('resetCamera'));
  assert.ok(!offered('waterGrid'));
  services.add('water');
  assert.ok(!offered('waterGrid'));
  services.add('openWater');
  for (const id of ['waveLayer','waterGrid','waves']) assert.ok(offered(id));
  services.delete('water');
  assert.ok(!offered('waveLayer'));
  services.add('radio');
  assert.ok(offered('radio') && !offered('audio'));
  for (const service of ['atc','teamSpeech','effects']) {
    services.add(service);
    assert.ok(offered('audio'));
    services.delete(service);
    assert.ok(!offered('audio'));
  }
  services.add('traffic');
  services.add('players');
  services.delete('players');
  assert.ok(offered('players') && offered('npc'));
  services.delete('traffic');
  assert.ok(!offered('players'));
  assert.equal(widgets.cycleCamera.gamepadHint,'D-pad ← / →');
  for (const w of Object.values(widgets)) if(w.role==='tab') assert.ok(w.iconPath);
});

const folder=buildScene();
const runtime=await import(pathToFileURL(join(folder,'rumoca_scene.js')));
await runtime.default({module_or_path:await readFile(join(folder,'rumoca_scene_bg.wasm'))});

for(const raw of [false,true]){
  test((raw?'Linux F310':'standard')+' Mode 2 claims Start and D-pad up/down without changing the view',t=>{
    const life=new AbortController();
    const pad={index:0,connected:true,id:'F310',mapping:raw?'':'standard',
      axes:raw?[.75,-1,-1,-.25,.5,-1,0,0]:[.75,-1,-.25,.5],
      buttons:Array.from({length:16},()=>({pressed:false,value:0}))};
    let draw;
    const keys=[],actions=[],samples=[];
    Object.assign(globalThis,{
      document:{querySelector:()=>false,hasFocus:()=>true},
      requestAnimationFrame:callback=>{draw=callback;return 1;},
      cancelAnimationFrame:()=>{draw=undefined;},
    });
    navigator.getGamepads=()=>[pad];
    t.after(()=>{
      life.abort();
      delete navigator.getGamepads;
      for(const key of ['document','requestAnimationFrame','cancelAnimationFrame'])delete globalThis[key];
    });
    const hud={runtime,look(){},activate:code=>actions.push(code)};
    const bindings=legend.buttons.map(code=>code==='pause'?'PadStart':code);
    bindGamepad({hud,bindings,signal:life.signal,codes:new Set(['PadStart','PadUp','PadDown']),
      change:(_,codes,down)=>{if(down)keys.push(...codes);},
      worker:{postMessage:({axes})=>samples.push([...axes])}});
    pad.buttons[raw?7:9].pressed=true;
    draw(10);
    draw(20);
    pad.buttons[raw?7:9].pressed=false;
    if(raw)pad.axes.splice(6,2,1,-1);
    else pad.buttons[12].pressed=pad.buttons[15].pressed=true;
    draw(30);
    if(raw)pad.axes.splice(6,2,0,1);
    else {
      pad.buttons[12].pressed=pad.buttons[15].pressed=false;
      pad.buttons[13].pressed=true;
    }
    draw(40);
    assert.deepEqual(samples,[[.75,-1,-.25,.5]]);
    assert.deepEqual(keys,['PadStart','PadUp','PadDown']);
    assert.deepEqual(actions,[]);
  });

  test((raw?'Linux F310':'standard')+' triggers split common lift and differential yaw',()=>{
    function look(left,right){
      const pad={connected:true,id:'F310',mapping:raw?'':'standard',
        axes:raw?[0,0,2*left-1,0,0,2*right-1,0,0]:[0,0,0,0],
        buttons:raw?[]:Array.from({length:16},(_,i)=>({value:i===6?left:i===7?right:0}))};
      const input=readPad(pad);
      assert.deepEqual(input.axes,[0,0,0,0]);
      const controller=new runtime.SessionController();
      for(let i=0;i<20;i++)controller.sample(input.axes,input.buttons,input.left,input.right,.08,false);
      const result=[controller.yaw(),controller.elevation()];
      controller.free();
      return result;
    }
    assert.deepEqual(look(0,0),[0,0]);
    assert.deepEqual(look(1,0),[1.88,0]);
    assert.deepEqual(look(0,1),[-1.88,0]);
    for(const [input,expected] of [[.52,Math.PI/4],[1,Math.PI/2]]) {
      const [turn,angle]=look(input,input);
      assert.equal(turn,0);
      assert.ok(Math.abs(angle-expected)<1e-12);
    }
    const [yaw,lift]=look(.25,1);
    assert.ok(yaw<0 && lift>0);
  });
}

test('Acro faces track independent pointers, applied axes and mode exit', t=>{
  const lifetime=new AbortController();
  const page=new EventTarget();
  const createElement=()=>Object.assign(new EventTarget(),{
    style:{},children:[],append(...nodes){this.children.push(...nodes);},
    remove(){this.removed=true;},setAttribute(){},
    getBoundingClientRect:()=>({left:0,top:0,width:100,height:100}),
    setPointerCapture(id){this.owner=id;},
    hasPointerCapture(id){return id===this.owner;},
    releasePointerCapture(){this.owner=undefined;},
  });
  globalThis.document={createElement};
  globalThis.addEventListener=page.addEventListener.bind(page);
  t.after(()=>{lifetime.abort();delete globalThis.document;delete globalThis.addEventListener;});
  const axes=['yaw','climb','right','forward'];
  const commands=new Map(),parent=createElement(),layouts=[];
  const update=transmitterPads(parent,{
    transmitter:{selector:'flightMode',detent:2,axes,labels:['Left','Right']},
    adjustments:axes.map(id=>({id,neutral:0,positive_left:id==='yaw'})),
  },(id,value)=>commands.set(id,value),lifetime.signal,active=>layouts.push(active));
  const [pads]=parent.children;
  const [left,right]=pads.children;
  const state=new Map([['flightMode',2],['yaw',1],['climb',-1],['right',0],['forward',0]]);
  update(state);
  assert.deepEqual(left.children[1].style,{left:'10%',top:'90%'});
  const event=(type,pointerId,clientX,clientY)=>Object.assign(new Event(type),{pointerId,button:0,clientX,clientY});
  left.dispatchEvent(event('pointerdown',1,50,0));
  right.dispatchEvent(event('pointerdown',2,100,50));
  left.dispatchEvent(event('pointermove',2,50,100));
  assert.deepEqual(axes.map(id=>commands.get(id)||0),[0,1,1,0]);
  left.dispatchEvent(event('lostpointercapture',1));
  assert.deepEqual(axes.map(id=>commands.get(id)),[0,0,1,0]);
  state.set('flightMode',0);
  update(state);
  assert.deepEqual(axes.map(id=>commands.get(id)),[0,0,0,0]);
  assert.deepEqual(layouts,[true,false]);
  assert.ok(pads.hidden);
  lifetime.abort();
  assert.ok(pads.removed);
});

test('capturing the pad neutralizes held commands until release, including after disconnect', t=>{
  const life=new AbortController();
  const pad={index:0,connected:true,mapping:'standard',axes:[0,-.9,0,0],
    buttons:Array.from({length:16},(_,i)=>({pressed:i===0,value:0}))};
  let draw, modal=false;
  const keys=[], samples=[];
  Object.assign(globalThis,{
    document:{querySelector:()=>modal,hasFocus:()=>true},
    requestAnimationFrame:callback=>{draw=callback;return 1;},
    cancelAnimationFrame:()=>{draw=undefined;},
  });
  navigator.getGamepads=()=>[pad];
  t.after(()=>{
    life.abort();
    delete navigator.getGamepads;
    for(const key of ['document','requestAnimationFrame','cancelAnimationFrame'])delete globalThis[key];
  });
  const hud={runtime,look(){},capturesPad:false,closePanel(){this.capturesPad=false;}};
  bindGamepad({hud,signal:life.signal,codes:new Set(['PadA','PadB']),
    change:(_,codes,down)=>keys.push([codes[0],down]),worker:{postMessage:({axes})=>samples.push([...axes])}});
  draw(10);
  modal=true;
  draw(20);
  modal=false;
  draw(30);
  pad.buttons[0].pressed=false;
  draw(40);
  assert.deepEqual(keys,[['PadA',true],['PadA',false]]);
  assert.deepEqual(samples,[[0,-.9,0,0],[]]);
  pad.axes.fill(0);
  draw(50);
  hud.capturesPad=true;
  pad.buttons[1].pressed=true;
  draw(60);
  draw(70);
  assert.equal(hud.capturesPad,false);
  assert.equal(keys.length,2);
  pad.buttons[1].pressed=false;
  draw(80);
  pad.buttons[0].pressed=true;
  draw(90);
  pad.connected=false;
  draw(100);
  pad.connected=true;
  draw(110);
  assert.deepEqual(keys.slice(2),[['PadA',true],['PadA',false]]);
  assert.deepEqual(samples.at(-1),[]);
});

test('compass and position require a pose and never report missing channels as zero',()=>{
  assert.equal(widgets.compass.requiresService,'pose');
  assert.equal(widgets.telemetry.requiresService,'pose');
  assert.equal(runtime.positionText(23.1,NaN,6),'East 23.1 m   North —\nUp 6.0 m');
  assert.equal(runtime.compassText(0,0,0,1),'HDG  090°  E');
  const half=Math.SQRT1_2;
  assert.equal(runtime.bodyBearing(0,0,half,half),undefined);
  assert.equal(runtime.compassText(0,0,half,half),'—');
});
