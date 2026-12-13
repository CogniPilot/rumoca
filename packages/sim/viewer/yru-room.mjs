import {createProfiledWorker} from './worker-profile.mjs';
import T from './vendor/three-browser.mjs';

export function roomView(parent,el,draw,settings){
  const root=new T.Group();root.rotation.x=-Math.PI/2;parent.add(root);
  const mesh=new T.LineSegments(new T.BufferGeometry(),new T.LineBasicMaterial({color:0x57bfd1,transparent:true,opacity:.17,depthWrite:false}));
  const arrows=new T.LineSegments(new T.BufferGeometry(),new T.LineBasicMaterial({vertexColors:true}));
  root.add(mesh,arrows);
  let worker,axes,lastPost=0,wasOn=false,rpm=0,centers;
  function buildGrid(grid){
    axes=grid;const [x,y,z]=grid,p=[];centers=[];
    for(const a of x)for(const b of y)p.push(a,b,z[0],a,b,z.at(-1));
    for(const a of x)for(const c of z)p.push(a,y[0],c,a,y.at(-1),c);
    for(const b of y)for(const c of z)p.push(x[0],b,c,x.at(-1),b,c);
    mesh.geometry.setAttribute('position',new T.Float32BufferAttribute(p,3));
    for(let k=1;k<z.length;k++)for(let j=1;j<y.length;j++)for(let i=1;i<x.length;i++)
      centers.push([(x[i]+x[i-1])/2,(y[j]+y[j-1])/2,(z[k]+z[k-1])/2,Math.min(x[i]-x[i-1],y[j]-y[j-1],z[k]-z[k-1])]);
    const count=centers.length*6*3;
    for(const a of ['position','color'])arrows.geometry.setAttribute(a,new T.BufferAttribute(new Float32Array(count),3));
    arrows.frustumCulled=false;draw();
  }
  const c=new T.Color(),v=new T.Vector3(),side=new T.Vector3();
  function field(data){
    if(data.error){el('room-status').textContent='Room CFD · '+data.error;return;}
    if(data.axes){buildGrid(data.axes);return;}
    if(!axes||!wasOn)return;
    const pos=arrows.geometry.attributes.position,color=arrows.geometry.attributes.color;let n=0;
    for(let i=0;i<centers.length;i++){
      const [x,y,z,h]=centers[i];v.fromArray(data.field,i*4);const speed=v.length();
      if(speed<.04)continue;
      v.multiplyScalar(.82*h*Math.min(1,speed/5)/speed);side.set(-v.y,v.x,0).multiplyScalar(.14);
      c.setHSL(.64-.64*Math.min(1,speed/8),.83,.59);
      for(const [t,s] of [[0,0],[1,0],[1,0],[.65,1],[1,0],[.65,-1]]){
        pos.setXYZ(n,x+t*v.x+s*side.x,y+t*v.y+s*side.y,z+t*v.z);color.setXYZ(n++,c.r,c.g,c.b);
      }
    }
    pos.needsUpdate=color.needsUpdate=true;arrows.geometry.setDrawRange(0,n);
    el('room-status').textContent='Room CFD · '+data.time.toFixed(2)+' s simulated · 4,032 graded cells · velocity, 0–8 m/s';
    draw();
  }
  function update(value=rpm,force=false){
    rpm=value;
    const on=el('fan-mode').checked,visible=el('view').value!=='flow'&&!document.hidden;
    mesh.visible=el('room-mesh').checked;arrows.visible=on&&el('room-field').checked;
    if(!worker&&(on||mesh.visible)){worker=createProfiledWorker(new URL('./yru-room-worker.mjs',import.meta.url),"Tunnel room");worker.onmessage=e=>field(e.data);}
    if(!worker)return;
    const now=performance.now();
    if(force||on!==wasOn||now-lastPost>300){
      worker.postMessage({running:on&&visible,reset:on!==wasOn,rpm,wire:settings()});lastPost=now;
      if(on!==wasOn){arrows.geometry.setDrawRange(0,0);el('room-status').textContent=on?'Starting room CFD…':'';}
      wasOn=on;
    }
  }
  for(const name of ['room-mesh','room-field','view'])el(name).addEventListener('change',()=>{update(rpm,true);draw();});
  return update;
}
