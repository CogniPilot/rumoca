import {bowSheet} from './bow-sheet.mjs';
import {
  displacedFlow,sceneAttitude,hullAxes,hullInterval,hullProbe,keelCrossing,wetChine,
  planingPower,planingDrop,pontoonJet,pontoonDrop
} from './generated/scene-projections.mjs';

// Two six-section runs per packet. Retain only the three forward volumes.
export function displacementFlow(){
  const previous=new Float64Array(6),flow=[];
  let last;
  return (stamp,strips,sources)=>{
    if(!strips||strips.length!==36||!Number.isFinite(stamp))return;
    if(stamp===last)return flow;
    for(let side=0;side<2;side++){
      const k=side*3,i=side*18+11,j=side*42+26;
      flow[side]=displacedFlow(strips[i],strips[i+3],strips[i+6],previous[k],previous[k+1],previous[k+2],
        sources?.[j]??0,sources?.[j+6]??0,sources?.[j+12]??0,stamp-(last??stamp));
      previous[k]=strips[i];previous[k+1]=strips[i+3];previous[k+2]=strips[i+6];
    }
    last=stamp;
    return flow;
  };
}

export function emitDrop(drops,{east,north,up,birth,ve,vn,vu,radius,level,clearance}){
  drops.emit(east,north,up,birth,ve,vn,vu,radius,level,clearance);
}

// Each section of the cruiser loft is a ring of eight vertices, starting at
// the deck centre and passing the port chine, keel and starboard chine.
export function planingSpray(T,scene,surface,waterStreaks,light){
  const group=new T.Group();scene.add(group);
  const sheet=bowSheet(T,group,surface,false,light);
  const drops=waterStreaks(T,group,'Bow spray',40960,true,light);
  let readFlow=displacementFlow();
  const history=Array.from({length:2},()=>({x:undefined,y:0,z:0,depth:new Float32Array(12)}));
  const contacts=[new T.Vector4(0,0,0,0),new T.Vector4(0,0,0,0)];
  let last,seed=-1;
  function clear(){last=undefined;sheet.hide();readFlow=displacementFlow();for(const h of history)h.x=undefined;for(const p of contacts)p.w=0;drops.clear();}
  function sample(time,pose,hull,speed,jets,stamp,strips,sources,support,profiles,detail){
    if(!detail||!hull||!pose){clear();return;}
    if(time===last)return;
    const {dt,reset}=hullInterval(time,last??time,1);
    if(reset)clear();
    sheet.hide();
    const flow=readFlow(stamp,strips,sources);
    const q=sceneAttitude(pose[3],pose[4],pose[5]);
    const probe=k=>hullProbe(pose[0],pose[1],q.x,q.y,q.z,q.w,hull[k],hull[k+1],hull[k+2]);
    const {c,s}=hullAxes(pose[5]);
    let keel={leadingX:0,leadingY:0,immersion:0};
    const sections=Array(2).fill({weight:0,reach:0,x:0,y:0,entry:0,wet:0});
    for(let i=0;i<12;i++){
      const k=24*i,center=probe(k+12);
      keel=keelCrossing(center.east,center.north,center.height,pose[2],surface(center.east,center.north,true),
        keel.leadingX,keel.leadingY,keel.immersion);
      for(let side=0;side<2;side++){
        const chine=probe(k+(side?15:9)),depth=history[side].depth,prev=sections[side];
        sections[side]=wetChine(side,c,s,center.east,center.north,chine.east,chine.north,
          surface(chine.east,chine.north,true),pose[2],chine.height,depth[i],dt,keel.immersion,hull[k+4],support??0,
          prev.weight,prev.reach,prev.x,prev.y,prev.entry,prev.wet);
        depth[i]=sections[side].depth;
      }
    }
    for(let side=0;side<2;side++){
      const prev=history[side],{weight,reach,x,y,entry,wet}=sections[side];
      if(!weight){prev.x=undefined;contacts[side].w=0;continue;}
      const j=6*side,{volume,rate,advected}=flow?.[side]??{volume:wet,rate:0,advected:0};
      const {power,lift,running,lead,inset,east,north,count,spraySpeed,sheet:visible,sheetSpeed}=planingPower(
        volume,rate,advected,jets?.[j+5]??0,jets?.[j+4]??0,jets?.[j+3]??0,speed,entry,wet,support??0,
        dt,Number(prev.x!==undefined),prev.x??0,prev.y,prev.power??0,prev.lift??0,
        x,y,c,s,side,reach,keel.leadingX,keel.leadingY,detail);
      contacts[side].set(x,y,reach,power);
      if(visible)sheet.update(side,x,y,c,s,sheetSpeed,profiles,power,dt,reach,lead,inset);
      const z=surface(east,north,true);
      for(let i=0;i<count;i++){
        const drop=planingDrop(side,c,s,running,lead,reach,inset,speed,spraySpeed,entry,lift,detail,
          prev.x,prev.y,prev.z,east,north,z,last,dt,i,count,seed);
        seed=drop.nextSeed;
        emitDrop(drops,drop);
      }
      Object.assign(prev,{x:east,y:north,z,power,lift});
    }
    last=time;
  }
  return {sample,contacts,draw:drops.draw,points:group,clear,dispose(){sheet.dispose();drops.dispose();group.removeFromParent();}};
}

// BowWavePatch supplies four jets in hull axes, two per pontoon. Each pair
// shares only its own forward displacement and its change since the last tick.
export function pontoonSpray(T,scene,surface,waterStreaks,light){
  const group=new T.Group();scene.add(group);
  const sheets=[bowSheet(T,group,surface,true,light),bowSheet(T,group,surface,true,light)];
  const drops=waterStreaks(T,group,'Pontoon spray',3072,true,light);
  // Smooth the sampled jet in hull coordinates. Filtering world positions
  // would make the bow sheet lag behind a moving or turning pontoon.
  const shoulders=Array(4);
  let readFlow=displacementFlow(),last,seed=-1;
  function clear(){
    last=undefined;readFlow=displacementFlow();shoulders.fill(undefined);
    for(const sheet of sheets)sheet.hide();
    drops.clear();
  }
  function sample(time,boat,velocity,jets,stamp,strips,sources,profiles,detail){
    if(!detail||!boat||!(velocity?.[0]>0)||jets?.length!==24){clear();return;}
    if(time===last)return;
    const {dt,reset}=hullInterval(time,last??time,0);
    if(reset)clear();
    const speed=velocity[0],{c,s}=hullAxes(boat.z);
    last=time;
    const flow=readFlow(stamp,strips,sources);
    for(let h=0;h<2;h++){
      const sheet=sheets[h];sheet.hide();
      if(!(flow?.[h].volume>0)){
        shoulders[2*h]=shoulders[2*h+1]=undefined;
        continue;
      }
      const {volume,rate,advected}=flow[h];
      for(let side=0;side<2;side++){
        const j=12*h+6*side,k=2*h+side,prev=shoulders[k];
        const jet=pontoonJet(volume,rate,advected,side,jets[j],jets[j+1],jets[j+4],jets[j+5],dt,
          Number(Boolean(prev)),prev?.power??0,prev?.along??0,prev?.beam??0,prev?.lift??0,boat.x,boat.y,c,s,detail,seed);
        seed=jet.nextSeed;
        const {power,lift,x,y,count}=jet;
        if(!jet.sheet){shoulders[k]=undefined;continue;}
        shoulders[k]=jet;
        sheet.update(side,x,y,c,s,speed,profiles,power,dt,0,0,0,h);
        if(!jet.more)continue;
        const z=surface(x,y,true);
        for(let i=0,more=jet.more;more;i++){
          const drop=pontoonDrop(side,c,s,x,y,z,time,dt,speed,jets[j+2],jets[j+3],lift,i,count,seed);
          seed=drop.nextSeed;
          more=drop.more;
          emitDrop(drops,drop);
        }
      }
    }
  }
  return {sample,draw:drops.draw,points:group,clear,dispose(){
    for(const sheet of sheets)sheet.dispose();
    drops.dispose();group.removeFromParent();
  }};
}
