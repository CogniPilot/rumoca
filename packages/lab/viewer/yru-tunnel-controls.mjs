import {guardedFrame} from './frame-errors.mjs';

function fanAudio(){
  let ctx,tone,filter,volume;
  return {
    async enable(){
      if(!ctx){
        ctx=new AudioContext();volume=ctx.createGain();volume.gain.value=0;volume.connect(ctx.destination);
        tone=ctx.createOscillator();tone.type='triangle';tone.connect(volume);tone.start();
        const buffer=ctx.createBuffer(1,ctx.sampleRate,ctx.sampleRate);
        const samples=buffer.getChannelData(0);
        for(let i=0;i<samples.length;i++)samples[i]=Math.random()*2-1;
        const noise=ctx.createBufferSource();noise.buffer=buffer;noise.loop=true;
        filter=ctx.createBiquadFilter();filter.type='lowpass';filter.Q.value=.55;
        noise.connect(filter).connect(volume);noise.start();
      }
      await ctx.resume();
    },
    update(hz,enabled){
      if(!ctx)return;
      tone.frequency.setTargetAtTime(Math.max(1,hz),ctx.currentTime,.06);
      filter.frequency.setTargetAtTime(180+hz*38,ctx.currentTime,.09);
      volume.gain.setTargetAtTime(enabled?.09*Math.min(1,hz/40):0,ctx.currentTime,.06);
    }
  };
}

export async function installTunnelControls({el,rig,rotors,draw,visibility,loadInstance,onOperatingPoint,onRpm}){
  const model=await loadInstance('../assets/yru-tunnel/TunnelOperatingPoint',{fanMode:0,imposedSpeed:7.28});
  const fan=el('fan-mode'),speed=el('imposed-speed'),yaw=el('rig-yaw'),sound=el('fan-audio'),audio=fanAudio();
  const maxSpeed=model.get('nominalJetSpeed');
  let frame=0,last=0,rpm=0,jet=0,sentSpeed=-1,lastSolve=0;
  function update(time,force=false){
    const dt=last?Math.min(.15,(time-last)/1000):0;last=time;
    model.set('fanMode',Number(fan.checked));model.set('imposedSpeed',Number(speed.value));
    model.set('elapsed',dt);model.set('previousRpm',rpm);model.set('previousJet',jet);model.advance(.01);
    let hz,q;[jet,q,rpm,hz]=model.getMany(['jetSpeed','dynamicPressure','fanRpm','bladePassFrequency']);
    const visible=!document.hidden&&el('view').value!=='flow';
    onRpm(rpm);
    audio.update(hz,visible&&fan.checked&&sound.checked);
    el('jet-speed').value=Number(speed.value).toFixed(2)+' m/s';el('rig-angle').value=yaw.value+'°';
    el('live-tunnel').textContent=jet.toFixed(2)+' m/s · '+q.toFixed(1)+' Pa'+(fan.checked?' · '+Math.round(rpm)+' rpm':'');
    rig.rotation.y=(Number(yaw.value)-19)*Math.PI/180;
    if(force||(Math.abs(sentSpeed-jet)>.02&&time-lastSolve>900)){
      onOperatingPoint(jet,Number(yaw.value));sentSpeed=jet;lastSolve=time;
    }
    if(visible&&rpm>0)for(const rotor of rotors)rotor.rotation.x+=rpm*dt*2*Math.PI/600;
    if(visible)draw();
    if(!frame&&visible&&fan.checked)frame=requestAnimationFrame(updateFrame);
  }
  const updateFrame=guardedFrame(time=>{frame=0;update(time);});
  function input(){update(performance.now(),true);}
  function mode(){
    if(fan.checked){rpm=0;jet=0;}
    speed.max=fan.checked?maxSpeed:15;sound.disabled=!fan.checked;
    if(fan.checked&&sound.checked)audio.enable().catch(()=>{sound.checked=false;});
    input();
  }
  fan.oninput=mode;
  sound.oninput=()=>{if(sound.checked)audio.enable().then(input).catch(()=>{sound.checked=false;});input();};
  speed.oninput=input;yaw.oninput=input;
  document.addEventListener('visibilitychange',()=>{last=0;if(frame)cancelAnimationFrame(frame);frame=0;input();});
  window.addEventListener('pagehide',()=>audio.update(0,false));
  el('view').addEventListener('change',input);
  function reference(){
    fan.checked=false;sound.disabled=true;speed.max=15;speed.value=model.get('referenceSpeed');
    yaw.value='19';el('vanes').checked=false;input();visibility();
  }
  el('paper-preset').onclick=reference;el('operating-controls').disabled=false;reference();
}
