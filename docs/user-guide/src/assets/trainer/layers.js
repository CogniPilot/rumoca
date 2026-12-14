// SPDX-License-Identifier: Apache-2.0
export function layerControls(parent,change,includeSlice=false) {
    const group=document.createElement('div');group.className='aircraft-layers';parent.append(group);
    const fields={};
    for(const [key,label,on] of [
        ['solid','Finite-thickness skin',true],['pressure','Pressure colors',true],['panels','Panel edges',true],
        ['lines','Streamlines',true],['particles','Flow particles',true],
        ['spar','Loaded spar',false],['vortices','Vortex lines',false],['slice','Volume mesh slice',false],
    ]) {
        if(key==='slice'&&!includeSlice)continue;
        const holder=document.createElement('label'),box=document.createElement('input');
        box.type='checkbox';box.checked=on;box.onchange=change;
        holder.append(box,' '+label);group.append(holder);fields[key]=box;
    }
    return {
        read:()=>Object.fromEntries(Object.entries(fields).map(([key,box])=>[key,box.checked&&!box.disabled])),
        mode(mode) {
            for(const key of ['lines','particles','vortices'])fields[key].disabled=mode!=='vlm';
            fields.pressure.disabled=mode==='ns'||mode==='structure';
            if(fields.slice)fields.slice.disabled=mode==='ns'||mode==='structure';
            fields.panels.parentNode.lastChild.textContent=mode==='ns'?' Cell edges':' Panel edges';
        },
    };
}

// A path row stores seconds per sample followed by XYZ coordinates at equal physical times.
export function flowGeometry(rows,phase,layers,add,dot) {
    for(let j=0;j<rows.length;j++) {
        const row=rows[j],count=(row.length-1)/3;
        const at=i=>row.slice(1+3*i,4+3*i);
        if(layers.lines) {
            for(let k=0;k<count-1;k+=6) {
                const points=[];
                for(let i=k;i<=Math.min(k+6,count-1);i++)points.push(at(i));
                add(points,'#6cc9c788',true);
            }
        }
        if(layers.particles) {
            for(let n=0;n<2;n++) {
                const step=(phase/row[0]+(j*.618033989+n*.5)*(count-1))%(count-1);
                const k=Math.floor(step),a=at(k),b=at(k+1);
                dot(a.map((v,i)=>v+(b[i]-v)*(step-k)));
            }
        }
    }
}

// The flow runs at 1/20 physical speed so that a tracer crossing the wing is visible.
export function flowClock(canvas,advance) {
    let visible=false,request=0,previous=0;
    const tick=now=>{
        request=0;
        if(!visible||document.hidden||!canvas.isConnected){previous=0;return;}
        if(!previous||now-previous>=32) {
            const elapsed=previous?Math.min(0.12,(now-previous)/1000):0;
            previous=now;
            if(!advance(elapsed)) {previous=0;return;}
        }
        request=requestAnimationFrame(tick);
    };
    const wake=()=>{if(visible&&!document.hidden&&!request)request=requestAnimationFrame(tick);};
    const visibility=()=>{previous=0;if(!document.hidden)wake();};
    const observer=new IntersectionObserver(entries=>{visible=entries[0].isIntersecting;previous=0;wake();});
    observer.observe(canvas);document.addEventListener('visibilitychange',visibility);
    return {wake,dispose(){cancelAnimationFrame(request);observer.disconnect();document.removeEventListener('visibilitychange',visibility);}};
}
