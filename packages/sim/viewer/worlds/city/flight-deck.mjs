import * as T from '../../vendor/three.module.mjs';

function legend(panel, controls, hover) {
  if(!panel)return;
  const values=controls.map(control=>control.value());
  const key=values.join('/')+':'+hover;
  if(panel.key===key)return;
  panel.key=key;
  const p=panel.paint;
  p.fillStyle='#161b20';
  p.fillRect(0,0,640,256);
  p.textAlign='center';
  p.font='bold 29px monospace';
  controls.forEach(({label},index)=>{
    const center=index*160+80;
    const value=values[index];
    p.fillStyle=p.strokeStyle=index===hover?'#53dcff':'#bcc3bb';
    p.fillText(label,center,45);
    p.lineWidth=4;
    p.beginPath();p.arc(center,128,51,0,Math.PI*2);p.stroke();
    p.fillStyle=value?'#8ddd9d':'#95978c';
    p.fillText(value===1?'ON':value?Math.round(value*100)+'%':'OFF',center,226);
  });
  panel.texture.needsUpdate=true;
}

function switches(pilot,settings){
  function control(label,description,key,levels=2) {
    const local=Object.hasOwn(settings,key);
    const value=()=>local?Number(settings[key]):pilot.lightSetting(key);
    function activate(){
      const current=value();
      const minimum=levels===4?.25:0;
      const next=levels===2?1-current:current===minimum?1:current-.25;
      if(local)settings[key]=next;
      else pilot.lightSetting(key,next);
    }
    return {label,description,value,activate};
  }
  return [
    [control('MASTER','Exterior lights','exteriorLightCommand'),control('NAV','Navigation lights','positionLightCommand'),
      control('STROBE','Strobe lights','strobeCommand'), control('RECOG','Recognition lights','recognitionCommand',5)],
    [control('LAMP','Flashlight · J','lamp'),control('FLOOD','Panel flood light','flood',5),
      control('SIMPLE','Simplified HUD','simple'),control('MFD','Display brightness','brightness',4)],
    [control('IR','Forward camera / flight instruments','video')],
    [control('MAP','Moving map / ILS guidance','map')],
  ];
}

export function mountFlightDeck({scene,camera,canvas,pilot,displays,signal,reset,redraw}) {
  const settings={lamp:0,flood:0,simple:0,brightness:1,video:1,map:1};
  const controls=switches(pilot,settings);
  const lamp=new T.SpotLight(0xffe3b5,0,2.3,.38,.83);
  const flood=new T.PointLight(0x8dffac,0,1.7);
  scene.add(lamp,lamp.target,flood);
  const hint=document.createElement('output');
  hint.style.cssText='position:fixed;z-index:40;pointer-events:none;background:#0d202ef0;color:white;padding:8px 14px;border-bottom:2px solid #4bddff;font:15px system-ui';
  hint.hidden=true;
  document.body.append(hint);
  signal.addEventListener('abort',()=>{
    hint.remove();
    scene.remove(lamp,lamp.target,flood);
    lamp.dispose();flood.dispose();
  },{once:true});
  const ray=new T.Raycaster(), point=new T.Vector2();
  const panels=[...displays.consoles,displays.left,displays.right].map((panel,i)=>i<2?panel?.mesh:panel?.pageKey);
  const targets=panels.filter(Boolean);
  let active=false,down,hover=-1,slot=-1;
  function pick(event){
    hover=slot=-1;
    hint.hidden=true;
    if(!active)return;
    const rect=canvas.getBoundingClientRect();
    point.set(2*(event.clientX-rect.left)/rect.width-1,1-2*(event.clientY-rect.top)/rect.height);
    camera.updateMatrixWorld();
    ray.setFromCamera(point,camera);
    const [hit]=ray.intersectObjects(targets,false);
    if(!hit)return;
    hover=panels.indexOf(hit.object);
    slot=controls[hover].length===1?0:Math.min(controls[hover].length-1,Math.floor(hit.uv.x*controls[hover].length));
    const control=controls[hover][slot];
    hint.textContent=control.description;
    hint.style.left=Math.max(0,Math.min(event.clientX+12,innerWidth-315))+'px';
    hint.style.top=Math.min(event.clientY+20,innerHeight-48)+'px';
    hint.hidden=false;
    return control;
  }
  canvas.addEventListener('pointermove',e=>{if(!e.buttons)pick(e);},{signal});
  canvas.addEventListener('pointerleave',()=>{hint.hidden=true;hover=-1;},{signal});
  canvas.addEventListener('pointerdown',e=>{down=e.button===0?e:null;},{signal});
  canvas.addEventListener('pointerup',e=>{
    if(down && Math.hypot(e.clientX-down.clientX,e.clientY-down.clientY)<5){
      pick(e)?.activate();
      redraw();
    }
    down=null;
  },{signal});
  addEventListener('keydown',event=>{
    if(event.defaultPrevented || event.repeat || event.target.closest?.('input,select,textarea,dialog,[contenteditable]'))return;
    if(event.code==='Home' && !event.shiftKey){event.preventDefault();reset();}
    if(active && event.code==='KeyI'){settings.map=1-settings.map;redraw();}
    if(active && event.code==='KeyJ'){settings.lamp=1-settings.lamp;redraw();}
  },{signal});
  return ()=>{
    active=displays.draw(camera,settings);
    if(!active){hint.hidden=true;hover=-1;}
    lamp.position.copy(camera.position);
    camera.getWorldDirection(lamp.target.position).add(camera.position);
    lamp.intensity=active?settings.lamp*5:0;
    flood.position.copy(camera.position);
    flood.intensity=active?settings.flood*.58:0;
    if(active)displays.consoles.forEach((panel,i)=>legend(panel,controls[i],hover===i?slot:-1));
  };
}
