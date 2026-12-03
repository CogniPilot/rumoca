// SPDX-License-Identifier: Apache-2.0
import {drawSection} from './view.js';
import {flowClock,layerControls} from './layers.js';

function readFrames(text) {
    const frames=[];
    let frame;
    for(const line of text.trim().split(/\r?\n/)) {
        const tag=line.slice(0,line.indexOf(','));
        if(!['frame','wing','hull','section','frameFlow','frameCell','frameSolid','frameSpar','frameFlex'].includes(tag))continue;
        const row=line.slice(tag.length+1).split(',').map(Number);
        if(row.some(v=>!Number.isFinite(v)))throw Error('Invalid design history');
        if(tag==='frame') {
            frame={meta:row,vlm:[],body:[],section:[],flow:[],cell:[],solid:[],spar:[],flex:[]};frames.push(frame);
        }else if(frame) {
            frame[{wing:'vlm',hull:'body',section:'section',frameFlow:'flow',frameCell:'cell',frameSolid:'solid',frameSpar:'spar',frameFlex:'flex'}[tag]].push(row);
        }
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

function airfoil(canvas,initial,current) {
    const {ctx,width,height}=surface(canvas,100);
    ctx.clearRect(0,0,width,height);
    const scale=Math.min(width-20,330),left=(width-scale)/2;
    function line(section,color,dash) {
        ctx.strokeStyle=color;ctx.setLineDash(dash);ctx.lineWidth=1.7;ctx.beginPath();
        section.forEach(([x,z],i)=>{const p=[left+x*scale,height*.56-z*scale];i?ctx.lineTo(...p):ctx.moveTo(...p);});
        ctx.closePath();ctx.stroke();ctx.setLineDash([]);
    }
    line(initial,'#a4b8bf',[3,4]);line(current,'#76dece',[]);
}

async function mount(host) {
    host.innerHTML=`<div class="replay-metrics"><div>Trimmed cruise power<strong></strong></div><div>Wing span<strong></strong></div><div>Wing taper<strong></strong></div><div>Mission limits met<strong></strong></div></div>
    <canvas class="replay-plane" tabindex="0" aria-label="Aircraft geometry and panel pressure, drag or use arrow keys to orbit"></canvas>
    <div class="replay-settings"></div><small class="pressure-key">Wing pressure jump <i></i> −2.4 to +2.4 kPa</small><div class="spar-reading"></div>
    <div class="replay-insets"><figure><figcaption>Wing root section · starting outline dashed</figcaption><canvas></canvas></figure><figure><figcaption>Trimmed cruise power (kW) by checkpoint</figcaption><canvas></canvas></figure></div>
    <div class="replay-transport"><button type="button" disabled>Play optimization</button><input aria-label="Optimization checkpoint" type="range" min="0" value="0" step="1" disabled><select aria-label="Playback speed"><option value=".5">0.5×</option><option value="1" selected>1×</option><option value="2">2×</option></select></div>
    <output>Loading the Modelica design history…</output>`;
    const plane=host.querySelector('.replay-plane'),[foil,chart]=host.querySelectorAll('figure canvas');
    const [power,span,taper,checks]=host.querySelectorAll('strong'),status=host.querySelector('output');
    const button=host.querySelector('button'),scrub=host.querySelector('input'),speed=host.querySelector('select');
    let frames=[],position=0,playing=false,phase=0,az=-.76,el=.64,previousIndex=-1;
    const options=layerControls(host.querySelector('.replay-settings'),()=>{draw(true);clock.wake();},true);
    const clock=flowClock(plane,dt=>{
        if(!frames.length)return false;
        const moving=options.read().particles;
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
        drawSection(ctx,width,height,from,'vlm',1,az,el,1.08,layers,index?frames[0]:null,phase);
        if(previousIndex===index&&!force)return;
        previousIndex=index;
        airfoil(foil,frames[0].section,from.section);plot(chart,frames,index);
        host.querySelector('.pressure-key').hidden=!layers.pressure;
        const [tip,rigid,bent,angle,stress,ratio]=from.flex[0];
        host.querySelector('.spar-reading').textContent=layers.spar?'Limit load · peak cap stress '+(stress/1e6).toFixed(1)+' MPa · tip deflection '+(100*ratio).toFixed(2)+'% of half-span. Cruise bending · tip '+(1000*tip).toFixed(0)+' mm · retrimmed power '+bent.toFixed(2)+' kW vs rigid '+rigid.toFixed(2)+' kW.':'';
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
        button.textContent='Play optimization';draw(true);clock.wake();
    }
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
