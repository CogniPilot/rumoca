import {createProfiledWorker} from './worker-profile.mjs';
import {sonarPanel,SonarNeighbors,SonarCluster,SonarAlarm,SonarReturn,SonarSelect} from './gui-charts.mjs';
import {fan,sonarHalfBearing,sonarRanges,sonarView,sonarEdge} from './cruiser-sonar-view.mjs';

// Group adjacent structure beams or nearby bait echoes in the measured volume.
export function nearestSonarContact(points){
  const structures=new Map(),fish=[],pending=new Set();
  let nearest=Infinity;
  for(const p of points){
    if(p.kind===fan.animal)nearest=Math.min(nearest,p.r);
    if(p.kind===fan.structure)structures.set(p.beam,p);
    if(p.kind===fan.fish)fish.push(p);
    if(p.kind===fan.structure||p.kind===fan.fish)pending.add(p);
  }
  for(const seed of pending){
    pending.delete(seed);
    const group=[seed],low=[Infinity,Infinity,Infinity],high=[-Infinity,-Infinity,-Infinity];
    let range=Infinity;
    for(let i=0;i<group.length;i++){
      const p=group[i];
      range=Math.min(range,p.r);
      for(let j=0;j<3;j++){low[j]=Math.min(low[j],p.xyz[j]);high[j]=Math.max(high[j],p.xyz[j]);}
      let neighbors=fish;
      if(p.kind===fan.structure){
        const adjacent=SonarNeighbors({beam:p.beam});
        neighbors=Object.values(adjacent).map(beam=>structures.get(beam));
      }
      for(const q of neighbors){
        if(!pending.has(q))continue;
        if(sonarEdge(p,q).nearby){pending.delete(q);group.push(q);}
      }
    }
    const [lowX,lowY,lowZ]=low,[highX,highY,highZ]=high;
    const {contact}=SonarCluster({count:group.length,kind:seed.kind,lowX,lowY,lowZ,highX,highY,highZ});
    if(contact)nearest=Math.min(range,nearest);
  }
  return Number.isFinite(nearest)?nearest:null;
}

export const imagingBeepInterval=rangeM=>SonarAlarm({rangeM}).intervalMs;

export function cruiserSonar(canvas,readout,rangeSelect,chart,showDisplay,observe,signal){
  const view=sonarView(canvas);
  let worker,busy=false,last=-Infinity,points,displayed,selected,chosenBeam,scanPose,requestPose;
  let range=sonarRanges[0];
  const labels=['',sonarPanel.bottom,sonarPanel.structure,sonarPanel.fish,sonarPanel.animal];
  function draw(){
    if(points&&displayed!==points){view.update(points);displayed=points;}
    view.draw(selected);
    if(scanPose)chart(scanPose,range,points);
    if(selected){
      const {r,kind,degrees,side,below}=selected;
      const direction=side?degrees.toFixed(0)+'° '+(side>0?sonarPanel.port:sonarPanel.starboard):sonarPanel.ahead;
      readout.value=labels[kind]+' · '+r.toFixed(1)+' m range · '+direction+' · '+below.toFixed(1)+' m deep';
    }else if(points)readout.value=sonarPanel.empty;
  }
  draw();
  canvas.dataset.range=String(range);
  rangeSelect.addEventListener('change',()=>{
    const value=Number(rangeSelect.value);
    if(!sonarRanges.includes(value)||value===range)return;
    range=value;canvas.dataset.range=String(range);last=-Infinity;
    points=displayed=selected=chosenBeam=undefined;
    canvas.dataset.returns='0';canvas.dataset.contact='';
    view.setRange(range);view.update([]);readout.value=sonarPanel.waiting;draw();
  });
  const panel=canvas.closest('details'),tabs=panel.querySelectorAll('[data-pane]');
  panel.addEventListener('toggle',()=>{if(showDisplay())draw();});
  for(const tab of tabs)tab.addEventListener('click',()=>{
    panel.dataset.view=tab.dataset.pane;
    for(const option of tabs)option.setAttribute('aria-pressed',String(option===tab));
  });
  canvas.addEventListener('pointerdown',event=>{
    const point=view.pick(event);
    if(point){selected=point;chosenBeam=point.beam;draw();}
  });
  function start(){
    worker=createProfiledWorker(new URL('./cruiser-sonar-worker.mjs',import.meta.url),"Imaging sonar");
    (signal??window).addEventListener(signal?'abort':'pagehide',()=>worker.terminate(),{once:true});
    worker.onmessage=({data})=>{
      busy=false;
      if(data.error){readout.value=sonarPanel.offline+' · '+data.error;return;}
      if(data.range!==range)return;
      scanPose=requestPose;
      const rows=data.echoes;
      points=[];selected=undefined;let nearest=Infinity,hasAnimal=0;
      for(let i=0;i<rows.length;i+=5){
        const r=rows[i],b=rows[i+1],e=rows[i+2],kind=rows[i+3],beam=rows[i+4];
        const {ahead,port,up,degrees,side,below}=SonarReturn({rangeM:r,bearing:b,elevation:e});
        const point={r,b,kind,beam,degrees,side,below,xyz:[ahead,port,up]};
        const {take,animal}=SonarSelect({kind,rangeM:r,nearest,hasAnimal});
        if(take){selected=point;nearest=r;hasAnimal=animal;}
        points.push(point);
      }
      const picked=points.find(p=>p.beam===chosenBeam);
      if(picked)selected=picked;else chosenBeam=undefined;
      canvas.dataset.returns=String(points.length);
      const contact=nearestSonarContact(points);
      canvas.dataset.contact=contact===null?'':contact.toFixed(2);
      observe(contact);
      if(showDisplay())draw();
    };
    worker.onerror=()=>{busy=false;readout.value=sonarPanel.offline;};
  }
  return function ping(now,pose,surfaceAt,fishState,animalState){
    if(busy||now-last<fan.periodMs)return;
    last=now;if(!worker)start();
    const school=fishState(),fish=new Float64Array(school?.positions.length??0);
    if(school)for(let i=0;i<school.restock.length;i++){
      const k=4*i;fish[k]=Number(school.restock[i]<=school.time);
      fish.set(school.positions.slice(k,k+3),k+1);
    }
    const animals=new Float64Array(40),tracks=animalState();
    for(let i=0;i<10;i++)animals.set(tracks.subarray(9*i,9*i+4),4*i);
    requestPose=Array.from(pose);
    busy=true;worker.postMessage({pose:requestPose,fish,animals,range,halfBearing:sonarHalfBearing,level:surfaceAt(pose[0],pose[1])},[fish.buffer,animals.buffer]);
  };
}
