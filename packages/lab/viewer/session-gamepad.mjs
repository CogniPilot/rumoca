import {guardedFrame, showPageError} from './frame-errors.mjs';
import {legend} from './gui-actions.mjs';

// Browser standard order and the unremapped Linux xpad layout used by the F310.
export function readPad(pad) {
  if (!pad?.connected || pad.axes.length<4) return;
  const raw=pad.mapping!=='standard';
  if (raw && !/045e|xbox|xinput|046d.*c21d|F310|F710/i.test(pad.id)) return;
  const a=pad.axes, xpad=raw && a.length>=6;
  const axes=[a[0],a[1],a[xpad?3:2],a[xpad?4:3]];
  const button=i=>pad.buttons[i]?.pressed ?? false;
  const level=i=>Math.min(1,Math.max(0,pad.buttons[i]?.value ?? 0));
  const down=xpad?a[7]>.5:button(13);
  // Crossing a diagonal while trimming must not change cameras.
  const buttons=[button(0),button(1),button(2),button(3),button(4),button(5),
    button(xpad?6:8),button(xpad?7:9),button(xpad?9:10),button(xpad?10:11),
    xpad?a[7]<-.5:button(12), down,
    xpad?a[6]<-.5:button(14),xpad?a[6]>.5:button(15)];
  const left=xpad?(a[2]+1)*.5:level(6);
  const right=xpad?(a[5]+1)*.5:level(7);
  return {axes,buttons,left,right};
}

export function bindGamepad({signal,codes=new Set(),change,worker,hud,bindings=legend.buttons}) {
  if (signal.aborted || !navigator.getGamepads) return;
  const controller=new hud.runtime.SessionController();
  let frame, index, previous, time=0, back=false;
  const release=()=>{
    if(!previous) return;
    for(const [i,code] of bindings.entries()){
      if(previous.buttons[i] && codes.has(code)) change('pad',[code],false);
    }
    worker?.postMessage({axes:[]});
    hud.look(0,0);
    previous=undefined;
  };
  const reset=()=>{
    if(index===undefined)return;
    controller.release();
    release();
    hud.gamepad?.(false);
    index=undefined;
  };
  const poll=guardedFrame(now=>{
    frame=requestAnimationFrame(poll);
    const dt=(now-time)/1000;
    time=now;
    if(document.hidden || !document.hasFocus()) return reset();
    let pads;
    try {pads=navigator.getGamepads();} catch {
      reset();
      cancelAnimationFrame(frame);
      return;
    }
    const pad=pads[index] ?? Array.from(pads).find(p=>readPad(p));
    const sample=readPad(pad);
    if(!sample || (index!==undefined && index!==pad.index)) return reset();
    if(index===undefined)hud.gamepad?.(true,bindings);
    index=pad.index;
    const {axes,buttons,left,right}=sample;
    const modal=!!document.querySelector('dialog[open],[aria-modal="true"]:not(dialog,[hidden])');
    const close=buttons[bindings.indexOf('menu')] || buttons[bindings.indexOf('PadB')];
    const exit=!modal && hud.capturesPad && close && !back;
    back=close;
    if(!controller.sample(axes,buttons,left,right,dt,modal || hud.capturesPad)){
      release();
      if(exit)hud.closePanel();
      return;
    }
    const yaw=controller.yaw(), pitch=controller.elevation();
    if(yaw!==(previous?.yaw??0)||pitch!==(previous?.pitch??0))hud.look(yaw,pitch);
    if(!previous || axes.some((v,i)=>v!==previous.axes[i])) worker?.postMessage({axes});
    const prior=previous;
    previous={axes,buttons,yaw,pitch};
    const canCycle=controller.can_cycle() && !legend.vertical.some(code=>buttons[bindings.indexOf(code)]);
    for(const [i,code] of bindings.entries()){
      if(buttons[i]===!!prior?.buttons[i])continue;
      if(codes.has(code)) change('pad',[code],buttons[i]);
      else if(buttons[i] && !code.startsWith('Pad') && (!code.endsWith('Camera') || canCycle)) hud.activate(code);
      if(!previous)break;
    }
  },error=>{
    cancelAnimationFrame(frame);
    try { reset(); } finally {
      showPageError(error,{title:'Controller input stopped',part:true});
    }
  });
  frame=requestAnimationFrame(poll);
  signal.addEventListener('abort',()=>{cancelAnimationFrame(frame);reset();controller.free();},{once:true});
  return reset;
}
