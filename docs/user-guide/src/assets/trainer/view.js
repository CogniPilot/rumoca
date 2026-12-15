// SPDX-License-Identifier: Apache-2.0
import {layerControls,flowClock,flowGeometry} from './layers.js';
// Project the geometry and fields written by Trainer.recordCase into a rotatable view.
export const methods = [
    ['vlm', 'Steady vortex lattice'], ['uvlm', 'Unsteady vortex lattice'],
    ['body', 'Fuselage source panels'], ['ns', '3D Navier–Stokes'],
];
const designs = [['baseline','Starting aircraft'], ['step','After three design steps'],
    ['local','Local optimum search'], ['multi','Twelve-start search'], ['refined','VLM-refined aircraft']];
const labels = ["Takeoff mass (kg)","Landing mass (kg)","Cruise shaft power (kW)","Trip plus 45 min reserve (kg)","Usable tank capacity (kg)","Landing stall at max mass (m/s)","Clean stall at max mass (m/s)","Sea-level climb at max mass (m/s)","Takeoff over 50 ft (m)","Landing over 50 ft (m)","Tip deflection at +3.8 g (half-span)","Cabin width (m)","Cabin height (m)","Cabin length (m)","Takeoff CG aft of leading edge (chord)","Arrival CG aft of leading edge (chord)","Solo forward CG (chord)","Takeoff static margin (chord)","Arrival static margin (chord)","Forward-CG tail authority (|CLt|)","Cruise tail authority (|CLt|)","Four adults, baggage and 50 kg fuel (kg)","Four-adult aft CG (chord)","Four-adult static margin (chord)","Full fuel plus 245 kg payload (kg)","Cruise gust bending load (g)","Directional stability estimate (1/rad)"];
const quantities = ['Span (m)','Wing area (m²)','Dihedral (°)','Camber (% chord)',
    'Thickness (% chord)','Fuselage length (m)','Fuselage radius (m)','Horizontal tail volume','Vertical tail volume','Wing tip/root chord','Aft camber knot offset (% chord)','Spar thickness knot offset (% chord)'];

function decode(text) {
    const record = {};
    for (const line of text.trim().split(/\r?\n/)) {
        if(line.startsWith('frame,'))break;
        const [tag, ...values] = line.split(',');
        (record[tag] ??= []).push(values.map(Number));
    }
    if (!record.ns || !record.wake || record.checks?.[0]?.length !== labels.length)
        throw Error('Incomplete aircraft recording');
    return record;
}

function palette(unit,light=1) {
    const anchors = [[56,108,193],[41,192,198],[226,233,204],[244,169,81],[202,73,70]];
    const v = Math.max(0,Math.min(1,unit))*4, i = Math.min(3,Math.floor(v));
    return 'rgb('+anchors[i].map((x,k)=>Math.round(light*(x+(v-i)*(anchors[i+1][k]-x)))).join(',')+')';
}
export function control(parent,label,options) {
    const holder=document.createElement('label'),select=document.createElement('select');
    holder.append(label+' ',select);parent.append(holder);
    select.setAttribute("aria-label",label);
    for(const [value,name] of options) select.add(new Option(name,value));
    return select;
}
function points(row,count,offset=0) {
    return Array.from({length:count},(_,i)=>row.slice(offset+3*i,offset+3*i+3));
}
function blend(a,b,t) {return a.map((x,i)=>x+t*(b[i]-x));}

export function drawSection(ctx,w,h,r,mode,age,azimuth,elevation,zoom,layers,start=null,phase=0) {
    const edges=layers.panels;
    const wingDeflection=layers.wingDeflection;
    // Trainer.point interpolates the half-span response between these nodes.
    // Recover the unloaded mesh from its recorded cruise displacement.
    function wingPoint([x,y,z],multiplier) {
        const last=r.spar.length-1;
        const station=Math.min(last,last*Math.abs(y)/r.spar[last][1]);
        const left=Math.min(last-1,Math.floor(station));
        const a=r.spar[left][3],b=r.spar[left+1][3];
        const limitBend=a+(station-left)*(b-a);
        const cruiseBend=limitBend*r.flex[0][0]/r.spar[last][3];
        return [x,y,z-cruiseBend+limitBend*multiplier];
    }
    const multiplier=wingDeflection?wingDeflection.loadMultiplier*wingDeflection.bendingScale:1;
    const origin=mode==='ns' ? 2.6 : 1.2, scale=Math.min(w/16,h/9)*zoom;
    const ca=Math.cos(azimuth),sa=Math.sin(azimuth),ce=Math.cos(elevation),se=Math.sin(elevation);
    const items=[];
    function project([x,y,z]) {
        x-=origin;
        const horizontal=x*ca+y*sa, depth=-x*sa+y*ca;
        return [w/2+scale*horizontal,h/2-scale*(z*ce-depth*se),depth*ce+z*se];
    }
    function add(vertices,color,wire=false,outline=false,dashed=false) {
        const p=vertices.map(project);
        items.push({p,color,wire,outline,dashed,depth:dashed?Infinity:p.reduce((s,v)=>s+v[2],0)/p.length});
    }
    const fuselageLength=(r.design?.[0]||r.meta?.slice(7))?.[5]||8.5;
    for(const row of r.body) {
        const verts=points(row,3),[a,b,c]=verts;
        const u=b.map((v,i)=>v-a[i]),v=c.map((q,i)=>q-a[i]);
        const nx=u[1]*v[2]-u[2]*v[1],ny=u[2]*v[0]-u[0]*v[2],nz=u[0]*v[1]-u[1]*v[0];
        const light=.72+.28*(-.3*nx-.3*ny+.9*nz)/(Math.hypot(nx,ny,nz)||1);
        const station=(a[0]+b[0]+c[0])/(3*fuselageLength)+.28,z=(a[2]+b[2]+c[2])/3;
        const paint=station>.15&&station<.51&&z>.22&&Math.abs(ny)>.25*Math.abs(nz)?[83,148,166]:z<-.08&&z>-.35?[38,109,129]:[219,228,225];
        const shade='rgb('+paint.map(channel=>Math.round(light*channel)).join(',')+')';
        add(verts,mode==='body'&&layers.pressure?palette((row[9]+1.5)/2.5):shade,false,edges&&mode==='body');
    }
    const pressure=mode==='uvlm'?r.uvlm.filter(v=>v[0]===age):null;
    const solid=layers.solid&&r.solid?.length, lattice=mode==='vlm'||mode==='uvlm';
    const jump=i=>pressure?pressure[i][3]:r.vlm[i][12];
    if(solid)for(const row of r.solid) {
        const vertices=points(row,3,1);
        const verts=wingDeflection&&row[0]<=30?vertices.map(p=>wingPoint(p,multiplier)):vertices;
        const [a,b,c]=verts;
        const ny=(b[2]-a[2])*(c[0]-a[0])-(b[0]-a[0])*(c[2]-a[2]);
        const nz=(b[0]-a[0])*(c[1]-a[1])-(b[1]-a[1])*(c[0]-a[0]);
        const brightness=.78+.18*Math.abs(nz)/(Math.hypot(ny,nz)||1);
        add(verts,lattice&&layers.pressure?palette(.5+jump(row[0]-1)/4800,brightness):'rgb('+[191,215,218].map(v=>Math.round(v*brightness)).join(',')+')',false,edges&&mode==='ns');
    }
    for(const [i,row] of r.vlm.entries()) {
        const vertices=points(row,4);
        const verts=wingDeflection&&i<30?vertices.map(p=>wingPoint(p,multiplier)):vertices;
        const isLattice=mode==='vlm'||mode==='uvlm';
        if(!solid)add(verts,isLattice&&layers.pressure?palette(.5+jump(i)/4800):'#9cb8bf',false,edges);
        else if(edges&&isLattice){add([...verts,verts[0]],'#12373a99',true);items.at(-1).depth+=.14;}
        if(mode==='vlm' && layers.vortices) {
            const a=blend(verts[0],verts[1],.25), b=blend(verts[3],verts[2],.25);
            add([a,b],'#2e293b',true);
            if (Math.abs(row[13])>.001) {
                const alpha=r.mission?.[0][6]??r.meta[6];
                for(const p of [a,b]) add([p,[p[0]+4*Math.cos(alpha),p[1],p[2]+4*Math.sin(alpha)]],'#73bec577',true);
            }
        }
    }
    if(mode==='uvlm') for(const row of r.wake) {
        if(row[0]!==age || Math.abs(row[1])<.001) continue;
        const p=points(row,4,2);add([...p,p[0]],palette(.5+row[1]/90),true);
    }
    if(mode==='ns') for(const [x,y,z,dx,dz,u] of r.cell) {
        add([[x-dx/2,y,z-dz/2],[x+dx/2,y,z-dz/2],[x+dx/2,y,z+dz/2],[x-dx/2,y,z+dz/2]],
            palette(u/(1.6*(r.fieldSpeed?.[0]?.[0]??r.mission[0][8]))),false,edges);
    }
    if(layers.slice&&mode!=='ns')for(const [x,y,z,dx,dz] of r.cell||[]) {
        const a=[x-dx/2,y,z-dz/2];add([a,[x+dx/2,y,a[2]],[x+dx/2,y,z+dz/2],[a[0],y,z+dz/2],a],'#83aecc73',true);
    }
    if(mode==='vlm'&&(layers.lines||layers.particles))flowGeometry(r.flow||[],phase,layers,add,p=>{
        const point=project(p);items.push({dot:true,p:[point],depth:point[2]});
    });
    const outline=wingDeflection?r:start;
    if(outline) {
        const outlineColor=wingDeflection?'#d5e5eb':'#9faeb6';
        // Show the unloaded wing in structure view and the starting planform in replay.
        for(let i=0;i<30;i++) {
            const vertices=points(outline.vlm[i],4);
            const p=wingDeflection?vertices.map(vertex=>wingPoint(vertex,0)):vertices;
            if(i%3===0)add([p[3],p[0]],outlineColor,true,false,Boolean(wingDeflection));
            if(i%3===2)add([p[1],p[2]],outlineColor,true,false,Boolean(wingDeflection));
            if(i<3)add([p[0],p[1]],outlineColor,true,false,Boolean(wingDeflection));
            if(i>=27)add([p[3],p[2]],outlineColor,true,false,Boolean(wingDeflection));
        }
    }
    ctx.fillStyle='#142831';ctx.fillRect(0,0,w,h);
    for(const item of items.sort((a,b)=>a.depth-b.depth)) {
        if(item.dot){ctx.beginPath();ctx.arc(item.p[0][0],item.p[0][1],1.9,0,2*Math.PI);ctx.fillStyle='#b0fff2';ctx.fill();continue;}
        ctx.beginPath();item.p.forEach(([x,y],i)=>i?ctx.lineTo(x,y):ctx.moveTo(x,y));
        if(!item.wire) {ctx.closePath();ctx.fillStyle=item.color;ctx.fill();}
        if(item.wire||item.outline) {
            ctx.strokeStyle=item.wire?item.color:'#10272e88';
            ctx.lineWidth=item.dashed?1.5:.8;
            if(item.dashed)ctx.setLineDash([5,4]);
            ctx.stroke();
            if(item.dashed)ctx.setLineDash([]);
        }
    }
    if((layers.spar||wingDeflection)&&r.spar)for(const side of [-1,1]) {
        for(let i=1;i<r.spar.length;i++) {
            const line=r.spar.slice(i-1,i+1).map(([x,y,z,bend])=>project([x,side*y,z+bend*multiplier]));
            ctx.strokeStyle=wingDeflection?'#76dece':palette(Math.min(1,r.spar[i-1][4]/110e6));ctx.lineWidth=3;
            ctx.beginPath();ctx.moveTo(...line[0].slice(0,2));ctx.lineTo(...line[1].slice(0,2));ctx.stroke();
        }
    }
}

export async function showStudy(container) {
    const host=document.createElement('section');host.className='aircraft-study';container.append(host);
    const heading=document.createElement('h3');heading.textContent='Inspect a CFD solution';host.append(heading);
    const controls=document.createElement('div');controls.className='aircraft-controls';host.append(controls);
    const design=control(controls,'Design',designs),method=control(controls,'CFD method',methods);
    const controls3D=layerControls(controls,()=>{redraw();clock.wake();});
    const canvas=document.createElement('canvas');canvas.setAttribute('aria-label','Rotatable aircraft pressure and flow field');
    canvas.tabIndex=0;host.append(canvas);
    const legend=document.createElement('div'),note=document.createElement('p'),summary=document.createElement('p');
    const wake=document.createElement('label');wake.innerHTML='Wake step <input type="range" min="1" max="8" value="8"> <output></output>';
    const details=document.createElement('details');details.innerHTML='<summary>Geometry and mission constraints</summary><div></div>';
    host.append(legend,wake,note,summary,details);
    const timeline=wake.querySelector('input'),ctx=canvas.getContext('2d');
    let az=-.55,el=.53,zoom=1,data,token=0;
    let phase=0;
    const clock=flowClock(canvas,dt=>{if(!data||method.value!=='vlm'||!controls3D.read().particles)return false;phase+=dt*.05;redraw();return true;});
    const cache=new Map();
    function redraw() {
        if(!data)return;
        const w=canvas.clientWidth||650,h=canvas.clientHeight||390,dpr=Math.min(2,devicePixelRatio);
        if(canvas.width!==Math.round(w*dpr)||canvas.height!==Math.round(h*dpr)){canvas.width=Math.round(w*dpr);canvas.height=Math.round(h*dpr);}ctx.setTransform(dpr,0,0,dpr,0,0);
        const mode=method.value,age=Number(timeline.value),meta=data.mission[0],ns=data.ns[0];
        drawSection(ctx,w,h,data,mode,age,az,el,zoom,controls3D.read(),null,phase);
        wake.hidden=mode!=='uvlm';
        wake.querySelector('output').value=age+' / 8 · '+(age*.85/meta[8]).toFixed(3)+' s';
        const scale=mode==='ns'?'0 — '+(1.6*meta[8]).toFixed(0)+' m/s':mode==='body'?'−1.5 — +1.0 Cp':'−2.4 — +2.4 kPa';
        legend.innerHTML='<i></i> '+scale;
        note.textContent={vlm:'Trimmed wing and tail pressure jump. Tracers follow the solved horseshoe field at 1/20 speed.',
            uvlm:'Instantaneous pressure jump and shed wake rings. Wake convection follows the incident air.',
            body:'Surface pressure coefficient on the isolated nonlifting fuselage. The wing and tail give orientation.',
            ns:ns[0].toLocaleString()+' fluid cells · span station +1.65 m · '+(1000*ns[2]).toFixed(1)+' ms since startup · max Courant '+ns[4].toFixed(2)+' · flux imbalance '+ns[3].toExponential(1)+' m³/s.'}[mode];
    }
    function show(record) {
        data=record;clock.wake();redraw();const m=data.mission[0],d=data.design[0];
        summary.textContent=m[0].toFixed(1)+' kW cruise shaft power · '+m[1].toFixed(0)+' kg at takeoff · L/D '+m[5].toFixed(2)+' · trimmed incidence '+(m[6]*180/Math.PI).toFixed(1)+'° · tail incidence '+(m[7]*180/Math.PI).toFixed(1)+'°';
        if(data.vlmPower)summary.textContent+=' · trimmed VLM power '+data.vlmPower[0][0].toFixed(1)+' kW';
        if(data.flex){const [tip,rigid,bent,,stress,ratio,iterations,residual]=data.flex[0];summary.textContent+=' · cruise tip '+(tip*1000).toFixed(1)+' mm · '+iterations+' coupling iterations · residual '+(residual*1000).toFixed(3)+' mm · rigid / bent '+rigid.toFixed(3)+' / '+bent.toFixed(3)+' kW · limit stress '+(stress/1e6).toFixed(1)+' MPa · limit tip '+(ratio*100).toFixed(2)+'% of half-span';}
        const cells=(row)=>'<tr>'+row.map(x=>'<td>'+x+'</td>').join('')+'</tr>';
        const geometry=d.map((v,i)=>cells([quantities[i],(i===2?v*180/Math.PI:i===3||i===4||i>=10?v*100:v).toFixed(3)]));
        const constraints=data.checks[0].map((v,i)=>cells([labels[i],v.toFixed(3),(data.sense[0][i]>0?'≤ ':'≥ ')+data.limits[0][i],data.sense[0][i]*(v-data.limits[0][i])<=1e-6?'Pass':'Outside']));
        details.lastChild.innerHTML='<table><tr><th>Geometry</th><th>Value</th></tr>'+geometry.join('')+'</table><table><tr><th>Mission check</th><th>Estimate</th><th>Limit</th><th>Result</th></tr>'+constraints.join('')+'</table>';
    }
    async function load() {
        const id=++token,key=design.value;
        try {
            if(!cache.has(key)) {
                note.textContent='Loading aircraft field…';
                const response=await fetch(new URL(key+'.csv',import.meta.url));
                if(!response.ok)throw Error('Field download failed');
                cache.set(key,decode(await response.text()));
            }
            if(id===token)show(cache.get(key));
        }catch(e){if(id===token)note.textContent=e.message;}
    }
    design.onchange=load;method.onchange=()=>{controls3D.mode(method.value);clock.wake();if(method.value==='ns'){az=0;el=.09;zoom=.84;}redraw();};
    timeline.oninput=redraw;
    canvas.onpointerdown=e=>canvas.setPointerCapture(e.pointerId);
    canvas.onpointermove=e=>{if(canvas.hasPointerCapture(e.pointerId)){az-=e.movementX*.008;el=Math.max(-1.4,Math.min(1.4,el+e.movementY*.008));redraw();}};
    canvas.onwheel=e=>{e.preventDefault();zoom=Math.max(.4,Math.min(3.5,zoom*Math.exp(-e.deltaY*.001)));redraw();};
    canvas.onkeydown=e=>{const k=e.key;if(!['ArrowLeft','ArrowRight','ArrowUp','ArrowDown'].includes(k))return;e.preventDefault();
        az+=k==='ArrowLeft'?.1:k==='ArrowRight'?-.1:0;el+=k==='ArrowUp'?.08:k==='ArrowDown'?-.08:0;redraw();};
    const observer=new ResizeObserver(redraw);observer.observe(canvas);
    let attached=host.isConnected;
    const lifecycle=new MutationObserver(()=>{if(host.isConnected)attached=true;else if(attached){observer.disconnect();clock.dispose();lifecycle.disconnect();}});
    lifecycle.observe(document.body,{childList:true,subtree:true});
    await load();
    if(data)await localControls(host,show,()=>data,design,cache);
}

async function localControls(host,show,read,selectDesign,cache) {
    if(!['localhost','127.0.0.1'].includes(location.hostname))return;
    const endpoint='http://127.0.0.1:8766';
    try {if(!(await fetch(endpoint+'/ready',{signal:AbortSignal.timeout(1000)})).ok)return;}catch{return;}
    const panel=document.createElement('details');
    panel.innerHTML='<summary>Run a new Modelica design</summary>';
    const form=document.createElement('form');panel.append(form);host.append(panel);
    const lo=[9.8,15.2,2.0053523,1.2,11.5,7.8,.57,.48,.035,.45,-1.2,-1.2];
    const hi=[12.4,19,8.0214091,4.5,17,9.1,.72,.85,.075,.90,1.2,1.2];
    const fields=[];
    function numeric(label,min,max,value) {
        const holder=document.createElement('label'),field=document.createElement('input');
        field.type='number';field.required=true;field.step='any';field.min=min;field.max=max;field.value=value;
        holder.append(label+' ',field);form.append(holder);return field;
    }
    const speed=numeric('Cruise speed (m/s TAS)',48,64,56.59);
    const run=control(form,'Search',[['1','Local'],['12','12 starts'],['0','Evaluate geometry']]);
    const steps=control(form,"Navier–Stokes steps",[["8","8"],["32","32"],["64","64"]]);
    const correction=document.createElement('label');
    correction.innerHTML='<input type="checkbox" checked> Refine using trimmed VLM power';form.append(correction);
    const d=read().design[0];
    for(let i=0;i<quantities.length;i++)fields.push(numeric(quantities[i],lo[i],hi[i],Math.min(hi[i],Math.max(lo[i],Number((d[i]*(i===2?180/Math.PI:i===3||i===4||i>=10?100:1)).toFixed(6))))));
    const copy=document.createElement("button");copy.type="button";copy.textContent="Use displayed geometry";
    copy.onclick=()=>read().design[0].forEach((v,i)=>{fields[i].value=Math.min(hi[i],Math.max(lo[i],v*(i===2?180/Math.PI:i===3||i===4||i>=10?100:1)));});form.append(copy);
    const btn=document.createElement('button'),status=document.createElement('output');
    btn.type='submit';btn.textContent='Compute aircraft and flow';form.append(btn,status);
    form.onsubmit=async e=>{
        e.preventDefault();btn.disabled=true;status.textContent='Running the Modelica study…';
        let active=true;
        const poll=setInterval(async()=>{try{
            const response=await fetch(endpoint+'/progress',{signal:AbortSignal.timeout(1200)});
            const message=await response.text();if(active&&response.ok&&message)status.textContent=message;
        }catch{}},1600);
        try {
            const response=await fetch(endpoint+'/study',{method:'POST',body:JSON.stringify({
                useLattice:correction.firstChild.checked,speed:speed.valueAsNumber,volumeSteps:Number(steps.value),starts:Math.max(1,Number(run.value)),iterations:run.value==='0'?0:80000,
                initialDesign:fields.map((f,i)=>Math.max(0,Math.min(1,(f.valueAsNumber-lo[i])/(hi[i]-lo[i]))))
            })});
            const text=await response.text();if(!response.ok)throw Error(text);
            const record=decode(text);cache.set('custom',record);
            if(!selectDesign.querySelector('[value=custom]'))selectDesign.add(new Option('My design','custom'));
            selectDesign.value='custom';show(record);status.textContent='Modelica study complete.';
            if(text.includes('\nframe,')) {
                document.dispatchEvent(new CustomEvent('aircraft-design-history',{detail:text}));
                const jump=document.createElement('a');jump.href='#optimization-replay';jump.textContent='Watch this run';status.append(' ',jump);
            }
        }catch(error){status.textContent=error.message;}finally{active=false;clearInterval(poll);btn.disabled=false;}
    };
}
