// SPDX-License-Identifier: Apache-2.0
import {drawSection,methods,control} from './view.js';
import {flowClock,layerControls} from './layers.js';

function readFrames(text) {
    const fields={wing:'vlm',hull:'body',section:'section',frameFlow:'flow',frameCell:'cell',
        frameSolid:'solid',frameSpar:'spar',frameFlex:'flex',knot:'knots',uvlm:'uvlm',
        wake:'wake',ns:'ns',cell:'cell',fieldSpeed:'fieldSpeed'};
    const frames=[];
    let frame;
    for(const line of text.trim().split(/\r?\n/)) {
        const separator=line.indexOf(','),tag=line.slice(0,separator);
        if(tag!=='frame'&&(!frame||!Object.hasOwn(fields,tag)))continue;
        const row=line.slice(separator+1).split(',').map(Number);
        if(row.some(v=>!Number.isFinite(v)))throw Error('Invalid design history');
        if(tag==='frame'){
            frame=Object.fromEntries(Object.values(fields).map(key=>[key,[]]));
            frame.meta=row;frames.push(frame);
        }else frame[fields[tag]].push(row);
    }
    if(!frames.length || frames.some(f=>f.meta.length!==19||f.flow.length!==20||!f.cell.length||f.solid.length!==852||f.spar.length!==16||f.flex.length!==1||f.vlm.length!==60||f.body.length!==168||f.section.length!==49))
        throw Error('Incomplete aircraft design history');
    return frames;
}

function surface(canvas,height) {
    const width=canvas.clientWidth,dpr=Math.min(2,window.devicePixelRatio);
    if(canvas.width!==Math.round(width*dpr)||canvas.height!==Math.round(height*dpr)) {
        canvas.width=Math.round(width*dpr);canvas.height=Math.round(height*dpr);
    }
    const ctx=canvas.getContext('2d');ctx.setTransform(dpr,0,0,dpr,0,0);
    return {ctx,width,height};
}

function plot(canvas,frames,index) {
    const {ctx,width,height}=surface(canvas,100);
    const power=frames.map(f=>f.meta[2]),lo=Math.floor(Math.min(...power)),hi=Math.max(lo+1,Math.ceil(Math.max(...power)));
    const x=i=>38+(width-55)*i/Math.max(1,frames.length-1);
    const y=p=>12+(height-33)*(hi-p)/(hi-lo);
    ctx.clearRect(0,0,width,height);ctx.font='11px system-ui';ctx.fillStyle='#abbfc7';
    for(const tick of [hi,lo]) {
        ctx.fillText(tick+'',8,y(tick)+4);ctx.strokeStyle='#384c55';
        ctx.beginPath();ctx.moveTo(x(0),y(tick));ctx.lineTo(x(frames.length-1),y(tick));ctx.stroke();
    }
    const join=(end,color)=>{
        ctx.strokeStyle=color;ctx.lineWidth=2;ctx.beginPath();
        for(let i=0;i<=end;i++)i?ctx.lineTo(x(i),y(power[i])):ctx.moveTo(x(i),y(power[i]));ctx.stroke();
    };
    join(frames.length-1,'#546d76');join(index,'#76dece');
    ctx.fillStyle='#f9bc6b';ctx.beginPath();ctx.arc(x(index),y(power[index]),4,0,2*Math.PI);ctx.fill();
    ctx.fillStyle='#abbfc7';ctx.fillText('Start',x(0),height-3);
    ctx.textAlign='right';ctx.fillText('Final design',x(frames.length-1),height-3);ctx.textAlign='left';
}

function airfoil(canvas,initial,current,knots) {
    const {ctx,width,height}=surface(canvas,100);
    ctx.clearRect(0,0,width,height);
    const scale=Math.min(width-20,330),left=(width-scale)/2;
    function line(section,color,dash) {
        ctx.strokeStyle=color;ctx.setLineDash(dash);ctx.lineWidth=1.7;ctx.beginPath();
        section.forEach(([x,z],i)=>{const p=[left+x*scale,height*.56-z*scale];i?ctx.lineTo(...p):ctx.moveTo(...p);});
        ctx.closePath();ctx.stroke();ctx.setLineDash([]);
    }
    line(initial,'#a4b8bf',[3,4]);line(current,'#76dece',[]);
    for(const [x,upper,lower,camberControl,thicknessControl] of knots) {
        const px=left+x*scale,top=height*.56-upper*scale,bottom=height*.56-lower*scale;
        const accent=camberControl||thicknessControl;
        ctx.fillStyle=accent?'#ffc26d':'#a6e6df';ctx.strokeStyle=accent?'#ffc26d':'#142831';
        if(accent){
            ctx.lineWidth=1;ctx.beginPath();ctx.moveTo(px,top);ctx.lineTo(px,bottom);ctx.stroke();
            ctx.font='10px system-ui';ctx.textAlign='center';
            ctx.fillText(camberControl?'Camber':'Thickness',px,Math.max(11,top-9));
        }
        for(const py of top===bottom?[top]:[top,bottom]){
            ctx.beginPath();ctx.arc(px,py,accent?3.4:2.1,0,2*Math.PI);ctx.fill();ctx.lineWidth=.8;ctx.stroke();
        }
    }
}

async function mount(host) {
    host.innerHTML=`<div class="replay-metrics"><div>VLM-trimmed cruise power<strong></strong></div><div>Wing span<strong></strong></div><div>Wing taper<strong></strong></div><div>Mission limits met<strong></strong></div></div>
    <canvas class="replay-plane" tabindex="0" aria-label="Aircraft geometry and panel pressure, drag or use arrow keys to orbit"></canvas>
    <div class="replay-settings"></div><label class="spar-load" hidden>Limit-load multiplier <input type="range" min="-1" max="1" value="1" step="0.01"></label><small class="pressure-key"><span>Wing pressure jump</span> <i></i> <span>−2.4 to +2.4 kPa</span></small><div class="spar-reading"></div>
    <div class="replay-insets"><figure><figcaption>Wing root spline · dots mark knots, dashed outline shows start</figcaption><canvas></canvas></figure><figure><figcaption>Trimmed cruise power (kW) by checkpoint</figcaption><canvas></canvas></figure></div>
    <div class="replay-transport"><button type="button" disabled>Play optimization</button><input aria-label="Optimization checkpoint" type="range" min="0" value="0" step="1" disabled><select aria-label="Playback speed"><option value=".5">0.5×</option><option value="1" selected>1×</option><option value="2">2×</option></select></div>
    <output>Loading the Modelica design history…</output>`;
    const plane=host.querySelector('.replay-plane'),[foil,chart]=host.querySelectorAll('figure canvas');
    const [power,span,taper,checks]=host.querySelectorAll('strong'),status=host.querySelector('output');
    const transport=host.querySelector('.replay-transport');
    const button=transport.querySelector('button'),scrub=transport.querySelector('input'),speed=transport.querySelector('select');
    const method=control(host.querySelector('.replay-settings'),'View',[
        ...methods,['structure','Wing deflection'],
    ]);
    const loadControl=host.querySelector('.spar-load');
    const load=loadControl.querySelector('input');
    const bendingScale=8;
    let frames=[],position=0,playing=false,phase=0,az=-.76,el=.64,previousIndex=-1;
    const options=layerControls(host.querySelector('.replay-settings'),()=>{draw(true);clock.wake();},true);
    const clock=flowClock(plane,dt=>{
        if(!frames.length)return false;
        const moving=method.value==='vlm'&&options.read().particles;
        if(!playing&&!moving)return false;
        phase+=dt*.05;
        if(playing)position=Math.min(frames.length-1,position+dt*Number(speed.value)/.75);
        draw();if(position>=frames.length-1&&playing)stop();
        return moving||playing;
    });
    function draw(force=false) {
        if(!frames.length||!plane.clientWidth)return;
        const index=Math.floor(position),from=frames[index];
        const {ctx,width,height}=surface(plane,plane.clientHeight);
        const layers=options.read();
        const mode=method.value;
        if(mode==='structure') {
            layers.wingDeflection={loadMultiplier:Number(load.value),bendingScale};
        }
        drawSection(ctx,width,height,from,mode,8,az,el,mode==='ns'?.82:1.08,layers,index?frames[0]:null,phase);
        if(previousIndex===index&&!force)return;
        previousIndex=index;
        airfoil(foil,frames[0].section,from.section,from.knots);plot(chart,frames,index);
        const key=host.querySelector('.pressure-key'),[name,scale]=key.querySelectorAll('span');
        key.hidden=mode==='structure'||(mode!=='ns'&&!layers.pressure);
        name.textContent={vlm:'Wing pressure jump',uvlm:'UVLM wake at '+(from.uvlm[0]?.[2]??0).toFixed(2)+' s · pressure jump',
            body:'Fuselage pressure coefficient',ns:'Airspeed at '+((from.ns[0]?.[2]??0)*1000).toFixed(1)+' ms'}[mode];
        scale.textContent=mode==='ns'?'0 to '+(1.6*from.fieldSpeed[0][0]).toFixed(0)+' m/s':mode==='body'?'−1.5 to +1.0':'−2.4 to +2.4 kPa';
        const [tip,rigid,bent,angle,stress,ratio]=from.flex[0];
        const sparReading=host.querySelector('.spar-reading');
        loadControl.hidden=mode!=='structure';
        if(mode==='structure') {
            const multiplier=Number(load.value);
            const tipMm=1000*from.spar.at(-1)[3]*multiplier;
            load.setAttribute('aria-valuetext',multiplier.toFixed(2)+' times the recorded limit load');
            sparReading.textContent=multiplier.toFixed(2)+'× limit load · Tip deflection '+tipMm.toFixed(1)+' mm · Bending shown '+bendingScale+'×';
        }else{
            sparReading.textContent=layers.spar?'Limit load · peak cap stress '+(stress/1e6).toFixed(1)+' MPa · tip deflection '+(100*ratio).toFixed(2)+'% of half-span. Cruise bending · tip '+(1000*tip).toFixed(0)+' mm · retrimmed power '+bent.toFixed(2)+' kW vs rigid '+rigid.toFixed(2)+' kW.':'';
        }
        const m=from.meta;power.textContent=m[2].toFixed(2)+' kW';span.textContent=m[7].toFixed(2)+' m';
        taper.textContent=m[16].toFixed(2);checks.textContent=m[5]+' / 27';scrub.value=String(index);
        const stage=m[0]?'VLM refinement '+m[1]:'Sizing iteration '+m[1];
        status.value=stage+' · checkpoint '+(index+1)+' of '+frames.length;
        scrub.setAttribute('aria-valuetext',status.value);
    }
    function stop() {
        playing=false;
        button.textContent=position===frames.length-1?'Replay optimization':'Play optimization';
    }
    function start(restart=false) {
        if(restart||position>=frames.length-1)position=0;
        playing=true;button.textContent='Pause';draw(true);clock.wake();
    }
    function play(){if(playing)stop();else start();}
    function install(text) {
        const next=readFrames(text);stop();position=0;previousIndex=-1;frames=next;
        scrub.max=String(frames.length-1);scrub.disabled=button.disabled=frames.length<2;
        const diagnostics=frames.every(f=>f.ns.length&&f.fieldSpeed.length&&f.cell[0]?.length===6&&f.uvlm.length===60&&f.wake.length&&f.body[0]?.length===10);
        for(const option of method.options)option.disabled=!['vlm','structure'].includes(option.value)&&!diagnostics;
        if(method.selectedOptions[0].disabled)method.value='vlm';
        options.mode(method.value);button.textContent='Play optimization';draw(true);clock.wake();
    }
    let aircraftOrbit;
    method.onchange=()=>{
        options.mode(method.value);
        if(method.value==='ns'||method.value==='structure'){
            aircraftOrbit??=[az,el];
            [az,el]=method.value==='structure'?[-1.35,.13]:[0,.09];
        }else if(aircraftOrbit){
            [az,el]=aircraftOrbit;aircraftOrbit=null;
        }
        draw(true);clock.wake();
    };
    load.oninput=()=>draw(true);
    load.onkeydown=e=>{
        // Keep the slider's native arrow-key behavior on mdBook pages.
        if(e.key==='ArrowLeft'||e.key==='ArrowRight')e.stopPropagation();
    };
    button.onclick=play;scrub.oninput=()=>{position=Number(scrub.value);stop();draw();};
    plane.onpointerdown=e=>plane.setPointerCapture(e.pointerId);
    plane.onpointermove=e=>{if(plane.hasPointerCapture(e.pointerId)){az-=e.movementX*.008;el=Math.max(-1.4,Math.min(1.4,el+e.movementY*.008));draw();}};
    plane.onkeydown=e=>{if(!['ArrowRight','ArrowLeft','ArrowDown','ArrowUp'].includes(e.key))return;
        e.preventDefault();az+=(e.key==='ArrowLeft'?.1:e.key==='ArrowRight'?-.1:0);el+=(e.key==='ArrowUp'?.1:e.key==='ArrowDown'?-.1:0);draw();};
    document.addEventListener('visibilitychange',()=>{if(document.hidden)stop();});
    document.addEventListener('aircraft-design-history',e=>{install(e.detail);start(true);});
    new ResizeObserver(()=>draw(true)).observe(plane);
    try {
        const response=await fetch(new URL('history.csv',import.meta.url));
        if(!response.ok)throw Error('Design history download failed');
        const text=await response.text();if(!frames.length)install(text);
    }catch(error){status.value=error.message;}
    return ()=>{if(frames.length)start(true);};
}
const host=document.getElementById('optimization-replay');
const ready=host&&mount(host);
const home=host?.parentElement;
export async function attachRunningReplay(container) {
    if(!host)return;
    const start=await ready;
    container.append(host);
    // The guide assembles the result off-screen before installing it in the document.
    requestAnimationFrame(function attached(){
        if(container.isConnected) {
            start();
            const observer=new MutationObserver(()=>{
                if(host.parentElement!==container){observer.disconnect();return;}
                if(!container.isConnected){home.append(host);observer.disconnect();}
            });
            observer.observe(document.body,{subtree:true,childList:true});
        } else if(host.parentElement===container)setTimeout(attached,50);
    });
}
