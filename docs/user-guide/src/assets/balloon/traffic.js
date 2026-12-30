// SPDX-License-Identifier: Apache-2.0
import {createBalloonWorld, audioLoop} from './scene.js';

const W = 256, H = 144;

// Identify connected orange silhouettes in the RGB basket image. Reject small,
// clipped and non-wing-like components before ranking by apparent wingspan.
export function detectAircraft(pixels, width=W, height=H) {
    const mask = new Uint8Array(width*height), stack = new Int32Array(mask.length);
    for (let i=0;i<mask.length;i++) {
        const r=pixels[4*i], g=pixels[4*i+1], b=pixels[4*i+2];
        mask[i]=Number(r>115 && r>1.65*g && g>1.25*b);
    }
    const boxes=[];
    for (let i=0;i<mask.length;i++) {
        if (!mask[i]) continue;
        let left=width,right=0,bottom=height,top=0,count=0,depth=1;
        stack[0]=i;mask[i]=0;
        while(depth) {
            const k=stack[--depth], x=k%width,y=Math.floor(k/width);
            left=Math.min(left,x);right=Math.max(right,x);bottom=Math.min(bottom,y);top=Math.max(top,y);count++;
            for(let dy=-1;dy<=1;dy++) for(let dx=-1;dx<=1;dx++){
                const xx=x+dx, yy=y+dy, n=yy*width+xx;
                if(xx>=0 && xx<width && yy>=0 && yy<height && mask[n]) {mask[n]=0;stack[depth++]=n;}
            }
        }
        const w=right-left+1,h=top-bottom+1;
        if(count>=4 && w>=4 && w>=1.7*h && left>0 && right<width-1 && bottom>0 && top<height-1)
            boxes.push({left,top,w,h});
    }
    return boxes.sort((a,b)=>b.w-a.w);
}

function airplane(T, world) {
    const plane=new T.Group(), paint=new T.MeshBasicMaterial({color:0xff6918});
    function ellipsoid(x,y,z,rx,ry,rz) {
        const mesh=new T.Mesh(new T.SphereGeometry(1,16,10),paint);
        mesh.position.set(x,y,z);mesh.scale.set(rx,ry,rz);plane.add(mesh);
    }
    ellipsoid(0,0,0,.60,.65,3.8);ellipsoid(0,.02,.4,6,.27,1.05);
    ellipsoid(0,.22,-2.85,2.3,.16,.57);ellipsoid(0,.63,-2.85,.13,.83,.58);
    world.add(plane);return plane;
}

function makePanel(host) {
    const panel=document.createElement('div');panel.className='balloon-observer';
    panel.innerHTML='<strong>Basket camera · aircraft detection</strong><canvas aria-label="Basket camera with detected aircraft outlined"></canvas><output class="detection"></output><output class="altitude"></output><label>Requested basket altitude <input type="range" min="6" max="80" value="35"> <output>35 m</output></label><label><input type="checkbox" checked> Automatic avoidance</label><strong class="result" role="status"></strong>';
    host.after(panel);
    const sensor=panel.querySelector('canvas');sensor.width=W;sensor.height=H;
    return {panel,sensor,range:panel.querySelector('[type=range]'),avoid:panel.querySelector('[type=checkbox]')};
}

export function createFlight(api) {
    const {THREE:T,scene,renderer,camera}=api, host=api.canvas.parentElement;
    const world=createBalloonWorld(T,scene,renderer);
    const planes=Array.from({length:6},()=>airplane(T,scene));
    const {panel,sensor,range,avoid}=makePanel(host);
    const ctx=sensor.getContext('2d'), image=ctx.createImageData(W,H);
    const rgb=new Uint8Array(W*H*4), target=new T.WebGLRenderTarget(W,H);
    target.texture.colorSpace=T.SRGBColorSpace;
    const eye=new T.PerspectiveCamera(2*Math.atan(H/(2*160))*180/Math.PI,W/H,.3,1300);
    const soundWind=audioLoop(host,'wind.opus',.22), soundFire=audioLoop(host,'burner.opus',.45);
    const silence=()=>{soundWind(false);soundFire(false);};
    function visibility(){if(document.hidden)silence();}
    document.addEventListener('visibilitychange',visibility);
    range.oninput=()=>{api.setLocal('cruise',Number(range.value));range.nextElementSibling.value=range.value+' m';};
    avoid.onchange=()=>api.setLocal('avoid',Number(avoid.checked));
    let last=-1, lastSeen=-100, popStart=0, previousOutcome=0, held=null;
    function capture(t,basket,x) {
        eye.position.set(x,basket+2.1,-1);eye.updateMatrixWorld();
        renderer.setRenderTarget(target);renderer.render(scene,eye);
        renderer.readRenderTargetPixels(target,0,0,W,H,rgb);renderer.setRenderTarget(null);
        for(let j=0;j<H;j++)image.data.set(rgb.subarray(j*4*W,(j+1)*4*W),(H-1-j)*4*W);
        ctx.putImageData(image,0,0);
        const boxes=detectAircraft(rgb);
        for(const b of boxes){
            ctx.strokeStyle='#b1ff6c';ctx.strokeRect(b.left-1,H-2-b.top,b.w+2,b.h+2);
        }
        const predicted=held ? held.distance-12*(t-lastSeen) : Infinity;
        // Keep the near airplane through image clipping. A smaller, distant
        // silhouette in the same frame must not replace it before passage.
        const candidate=boxes.find(b=>!held || predicted>100 || predicted < -14
            || Math.abs(1920/b.w-predicted)<Math.max(10,.38*predicted));
        if(candidate){
            const distance=1920/candidate.w;
            const height=basket+2.1+(candidate.top-candidate.h/2+1-H/2)*distance/160;
            held={distance, height, side:(candidate.left+candidate.w/2-W/2)*distance/160};lastSeen=t;
        } else if(predicted < -14 || predicted>100 && t-lastSeen>1) held=null;
        const detected=panel.querySelector('.detection');
        if(held){
            const distance=Math.max(1,held.distance-12*(t-lastSeen));
            api.setLocal('imageWidth',1920/distance);
            api.setLocal('imageOffset',held.side*160/distance);
            api.setLocal('imageElevation',(held.height-basket-2.1)*160/distance);
            detected.textContent=(candidate?'Aircraft':'Predicted passage')+' · '+distance.toFixed(0)+' m ahead · '+held.height.toFixed(1)+' m altitude';
        } else {
            api.setLocal('imageWidth',0);detected.textContent='Scanning for incoming aircraft';
        }
    }
    function draw(){
        const t=api.get('clock')||0, basket=api.get('basket')||0, x=api.get('drift')||0, outcome=api.get('outcome')||0;
        if(t<last || (previousOutcome && !outcome)){
            last=-1;held=null;lastSeen=-100;range.value=api.getLocal('cruise');range.nextElementSibling.value=range.value+' m';avoid.checked=!!api.getLocal('avoid');
        }
        planes.forEach((p,i)=>p.position.set(x+api.get('across'+(i+1)),api.get('planeHeight'+(i+1)),-api.get('forward'+(i+1))-1));
        world.balloon.position.set(x,basket,0);world.shadow.position.set(x+3,.1,1);world.shadow.scale.set(7,5,1);
        world.flame.visible=outcome===0 && api.get('command')>.1;
        soundWind(!outcome && !document.hidden);soundFire(world.flame.visible && !document.hidden);
        camera.position.set(x+24,basket+10,35);camera.lookAt(x,basket+11,-5);world.horizon.position.copy(camera.position);
        if(outcome!==1){world.canopy.scale.setScalar(1);world.canopy.position.y=0;}
        else {
            if(previousOutcome!==1)popStart=performance.now();
            const a=Math.min(1,(performance.now()-popStart)/850);
            world.canopy.scale.set(1+.4*Math.sin(a*Math.PI)-a,1-a,1+.4*Math.sin(a*Math.PI)-a);
            world.canopy.position.y=2*a;
        }
        if(t-last>=.16 || last<0){capture(t,basket,x);last=t;}
        panel.querySelector('.altitude').value='Basket '+basket.toFixed(1)+' m · PID target '+Number(api.get('target')).toFixed(1)+' m · envelope '+Number(api.get('top')).toFixed(1)+' / '+Math.round(api.get('top')+api.get('headroom'))+' m';
        panel.querySelector('.result').textContent=['','Flight lost · envelope struck an aircraft','Flight lost · altitude ceiling exceeded','Flight complete · six aircraft passed'][outcome]||'';
        previousOutcome=outcome;
    }
    function dispose(){
        silence();document.removeEventListener('visibilitychange',visibility);target.dispose();
        world.textures.forEach(t=>t.dispose());
        scene.traverse(o=>{o.geometry?.dispose();o.material?.dispose();});panel.remove();
    }
    return {draw,silence,dispose};
}
