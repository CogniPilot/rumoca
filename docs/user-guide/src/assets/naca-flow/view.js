// SPDX-License-Identifier: Apache-2.0
// Sample settled cell velocities for the speed field and streamline paths.
function fieldCanvas(field, shape) {
    const {nx, ny, values} = field;
    const dx = 4/nx;
    const [m, p, t, angle] = shape, a = angle*Math.PI/180;
    const width = 720, height = 270, scale = width/4;
    const canvas = document.createElement('canvas');
    canvas.width=width; canvas.height=height;
    const ctx = canvas.getContext('2d');
    const image=document.createElement('canvas');
    image.width=nx; image.height=ny;
    const g=image.getContext('2d'), pixels=g.createImageData(nx,ny);
    const stops=[[18,33,78],[23,113,161],[39,184,169],[251,223,111],[208,78,68]];
    for(let j=0;j<ny;j++) for(let i=0;i<nx;i++){
        const k=3*(j*nx+i), color=Math.min(4,Math.hypot(values[k],values[k+1])*4/1.5);
        const l=Math.min(3,Math.floor(color)), f=color-l, n=4*((ny-1-j)*nx+i);
        for(let d=0;d<3;d++) pixels.data[n+d]=stops[l][d]*(1-f)+stops[l+1][d]*f;
        pixels.data[n+3]=255;
    }
    g.putImageData(pixels,0,0);ctx.drawImage(image,0,0,width,height);
    function velocity(x,y) {
        const cx=x/dx-.5, cy=(y+.75)/dx-.5, i=Math.floor(cx), j=Math.floor(cy);
        if(i<0 || i>=nx-1 || j<0 || j>=ny-1) return null;
        const k=3*(j*nx+i), fx=cx-i, fy=cy-j;
        return [0,1].map(d=>(1-fy)*((1-fx)*values[k+d]+fx*values[k+3+d])
            +fy*((1-fx)*values[k+3*nx+d]+fx*values[k+3*nx+3+d]));
    }
    ctx.strokeStyle='rgba(255,255,255,.68)';ctx.lineWidth=.9;
    for (let line=0;line<23;line++) {
        let x=dx, y=-.70+line*1.4/22;
        ctx.beginPath();ctx.moveTo(x*scale,(.75-y)*scale);
        for(let step=0;step<400;step++){
            const v=velocity(x,y); if(!v || Math.hypot(...v)<.04) break;
            const mid=velocity(x+.01*v[0],y+.01*v[1]);if(!mid) break;
            x+=.02*mid[0];y+=.02*mid[1];ctx.lineTo(x*scale,(.75-y)*scale);
        }
        ctx.stroke();
    }
    ctx.beginPath();
    for(let n=0;n<=200;n++){
        const s=(1+Math.cos(n*Math.PI/100))/2;
        const camber=m/(s<p?p*p:(1-p)**2)*(s<p?2*p*s-s*s:1-2*p+2*p*s-s*s);
        const thick=5*t*(.2969*Math.sqrt(s)-.126*s-.3516*s*s+.2843*s**3-.1036*s**4);
        const h=camber+(n<100?thick:-thick);
        const x=1+s*Math.cos(a)+h*Math.sin(a), y=-s*Math.sin(a)+h*Math.cos(a);
        ctx.lineTo(x*scale,(.75-y)*scale);
    }
    ctx.closePath();ctx.fillStyle='#172936';ctx.fill();ctx.strokeStyle='white';ctx.stroke();
    return canvas;
}

export function designFlow(container, shapes) {
    const display=document.createElement('canvas');
    display.width=720;display.height=270;display.style.cssText='width:100%;height:auto;display:block';
    display.setAttribute('aria-label','Solved two-dimensional speed and streamlines at the selected design');
    const status=document.createElement('output');
    container.append(display,status);
    const keys=shapes.map(s=>s.join(',')), unique=[...new Map(shapes.map((s,i)=>[keys[i],s])).values()];
    const indices=new Map(unique.map((s,i)=>[s.join(','),i])), fields=new Map();
    let current=0, error='';
    const ctx=display.getContext('2d');
    function draw(frame) {
        current=frame;
        const idx=indices.get(keys[frame]), item=fields.get(idx);
        ctx.clearRect(0,0,720,270);
        if(item) {
            ctx.drawImage(item.image,0,0);
            status.textContent='Speed |V|/U · blue 0, teal 0.75, red ≥1.5 · Re 100 · max residual '+item.residual.toExponential(1);
        } else {
            status.textContent=error || 'Solving steady flow · '+fields.size+' / '+unique.length+' geometries';
        }
    }
    const worker=new Worker(new URL('worker.js',import.meta.url),{type:'module'});
    // The guide assembles its output offscreen before attaching it.
    const observer=new MutationObserver(()=>{if(!container.isConnected){worker.terminate();observer.disconnect();}});
    const finish=()=>{worker.terminate();observer.disconnect();};
    worker.onmessage=({data})=>{
        if(data.error){error=data.error;finish();}
        else {
            fields.set(data.i,{image:fieldCanvas(data,unique[data.i]),residual:data.residual});
            if(fields.size===unique.length)finish();
        }
        draw(current);
    };
    worker.onerror=e=>{error=e.message || 'Could not start the 2D flow solver';finish();draw(current);};
    worker.postMessage(unique);
    requestAnimationFrame(()=>{if(container.isConnected)observer.observe(document.body,{childList:true,subtree:true});else finish();});
    return draw;
}
