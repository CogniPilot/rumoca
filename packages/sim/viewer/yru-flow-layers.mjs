import T from './vendor/three-browser.mjs';
import {flowParticleMaterial} from './wreck-particle-material.mjs';
import {guardedFrame} from './frame-errors.mjs';

const tint=new T.Color();
function rgb(value,lo,hi){
  return tint.setHSL(.64-.64*T.MathUtils.clamp((value-lo)/Math.max(1e-8,hi-lo),0,1),.85,.58).toArray();
}
export function flowLayers(root,el,draw){
  let data,frame=0,playing=false,phase=0,lastTime=0,wakeElapsed=0,visible=true,jet=0;
  const tracks=new T.LineSegments(new T.BufferGeometry(),new T.LineBasicMaterial({vertexColors:true,transparent:true,opacity:.68}));
  const particles=new T.Points(new T.BufferGeometry(),flowParticleMaterial({vertexColors:true,size:.024}));
  const wake=new T.LineSegments(new T.BufferGeometry(),new T.LineBasicMaterial({vertexColors:true}));
  const slice=new T.Mesh(new T.BufferGeometry(),new T.MeshBasicMaterial({vertexColors:true,side:T.DoubleSide,transparent:true,opacity:.88,depthWrite:false}));
  root.add(tracks,particles,wake,slice);
  function geometry(object,points,colors,indices){
    object.geometry.dispose();
    const g=new T.BufferGeometry();g.setAttribute('position',new T.Float32BufferAttribute(points,3));
    g.setAttribute('color',new T.Float32BufferAttribute(colors,3));if(indices)g.setIndex(indices);
    object.geometry=g;
  }
  function wakeFrame(){
    const snap=data?.wake[Number(el('wake-frame').value)],p=[],c=[];
    if(snap){
      const max=Math.max(.001,...snap.strength.map(Math.abs));
      for(let strip=0;strip<10;strip++)for(let row=0;row<snap.rows;row++){
        const cell=strip*12+row,color=rgb(Math.abs(snap.strength[cell]),0,max);
        for(let edge=0;edge<4;edge++)for(const vertex of [edge,(edge+1)%4]){
          const i=12*cell+3*vertex;p.push(...snap.points.slice(i,i+3));c.push(...color);
        }
      }
      el('wake-time').value=snap.time.toFixed(2)+' s after startup · prescribed wake convection';
    }else el('wake-time').value='';
    geometry(wake,p,c);draw();
  }
  function showSection(){
    slice.visible=Boolean(data?.slice&&el('air-section').value);
    if(!slice.visible)return;
    const field=data.slice,mode=el('air-section').value,values=field[mode],sorted=values.slice().sort((a,b)=>a-b);
    const lo=mode==='speed'?sorted[Math.floor(sorted.length*.02)]:0,hi=sorted[Math.floor(sorted.length*.98)];
    const indices=[];
    for(let j=0;j<30;j++)for(let i=0;i<44;i++){const k=j*45+i;indices.push(k,k+1,k+45,k+1,k+46,k+45);}
    geometry(slice,field.points,values.flatMap(v=>rgb(v,lo,hi)),indices);
    el('air-legend').textContent='Blue '+lo.toPrecision(3)+' → red '+hi.toPrecision(3)+(mode==='speed'?' m/s':' s⁻¹')+' · section percentile scale';
  }
  function tick(now){
    frame=0;if(!visible||document.hidden||!data)return;
    const dt=lastTime?Math.min(.1,(now-lastTime)/1000):0;lastTime=now;phase+=dt;
    if(playing&&data.wake.length){
      wakeElapsed+=dt;
      if(wakeElapsed>.2){wakeElapsed=0;el('wake-frame').value=(Number(el('wake-frame').value)+1)%data.wake.length;wakeFrame();}
    }
    if(particles.visible&&data.tracks.length){
      const pos=particles.geometry.attributes.position,col=particles.geometry.attributes.color;
      for(const [n,{path,travel,speed}] of data.tracks.entries()){
        const duration=travel.at(-1),t=(phase+duration*((n*.6180339)%1))%duration;
        let hi=1;while(hi<travel.length-1&&travel[hi]<t)hi++;
        const f=(t-travel[hi-1])/Math.max(1e-8,travel[hi]-travel[hi-1]);
        for(let axis=0;axis<3;axis++)pos.array[n*3+axis]=T.MathUtils.lerp(path[(hi-1)*3+axis],path[hi*3+axis],f);
        col.array.set(rgb(T.MathUtils.lerp(speed[hi-1],speed[hi],f),.65*jet,1.35*jet),3*n);
      }
      pos.needsUpdate=col.needsUpdate=true;
    }
    draw();schedule();
  }
  const tickFrame=guardedFrame(tick);
  function schedule(){if(!frame&&visible&&!document.hidden&&data&&(particles.visible&&data.tracks.length||playing&&data.wake.length))frame=requestAnimationFrame(tickFrame);}
  function toggles(){
    tracks.visible=el('paper-streams').checked;particles.visible=el('air-particles').checked;wake.visible=el('air-wake').checked;
    el('wake-control').hidden=!wake.visible;el('air-plane').hidden=!el('air-section').value;
    showSection();schedule();draw();
  }
  el('wake-play').onclick=()=>{playing=!playing;el('wake-play').textContent=playing?'Pause wake':'Play wake';schedule();};
  el('wake-frame').oninput=wakeFrame;
  document.addEventListener('visibilitychange',()=>{lastTime=0;schedule();});
  return {toggles,view(on){visible=on;root.visible=on;schedule();},
    set(next,speed){
      data=next;jet=speed;const points=[],colors=[];
      for(const {path,speed} of data.tracks)for(let i=1;i<speed.length;i++)for(const n of [i-1,i]){
        points.push(...path.slice(n*3,n*3+3));colors.push(...rgb(speed[n],.65*jet,1.35*jet));
      }
      geometry(tracks,points,colors);
      const count=3*data.tracks.length;geometry(particles,new Float32Array(count),new Float32Array(count));particles.frustumCulled=false;
      wakeFrame();toggles();
    }
  };
}
