import {bowSheet} from './bow-sheet.mjs';

// The 10 Hz displacement packet contains two runs of six [E,N,volume]
// samples. Keep the unsteady term separate from the steady U*delta(area)
// already provided in the model's line sources. All fluxes are in m³/s.
export function displacementFlow(){
  const previous=new Float64Array(12),flow=[{},{}];
  let last;
  return (stamp,strips,sources)=>{
    if(!strips||strips.length!==36||!Number.isFinite(stamp))return;
    if(stamp===last)return flow;
    const dt=stamp-last;
    for(let side=0;side<2;side++){
      let volume=0,rate=0,advected=0;
      for(let i=3;i<6;i++){
        const k=6*side+i,v=strips[k*3+2];
        volume+=v;
        if(dt>.0001&&dt<=.4)rate+=(v-previous[k])/dt;
        previous[k]=v;
        advected+=Math.max(0,sources?.[6*(side*7+i+1)+2]??0);
      }
      Object.assign(flow[side],{volume,rate,advected});
    }
    last=stamp;
    return flow;
  };
}

function sprayRandom(){
  let seed=6173;
  return ()=>{seed=(Math.imul(seed,1664525)+1013904223)>>>0;return seed/4294967296;};
}

// Each section of the cruiser loft is a ring of eight vertices, starting at
// the deck centre and passing the port chine, keel and starboard chine.
export function planingSpray(T,scene,surface,waterStreaks,light){
  const group=new T.Group();scene.add(group);
  const sheet=bowSheet(T,group,surface,false,light);
  const drops=waterStreaks(T,group,'Bow spray',40960,true,light);
  let readFlow=displacementFlow();
  const rotation=new T.Euler(),point=new T.Vector3();
  const history=Array.from({length:2},()=>({x:undefined,y:0,z:0,depth:new Float32Array(12)}));
  const contacts=[new T.Vector4(0,0,0,0),new T.Vector4(0,0,0,0)];
  let last;
  const random=sprayRandom();
  function clear(){last=undefined;sheet.hide();readFlow=displacementFlow();for(const h of history)h.x=undefined;for(const p of contacts)p.w=0;drops.clear();}
  function sample(time,pose,hull,speed,jets,stamp,strips,sources,support,profiles,detail){
    if(!detail||!hull||!pose){clear();return;}
    if(time===last)return;
    if(last!==undefined&&(time<last||time-last>.25||time-last<.00001))clear();
    const dt=time-(last??time);
    sheet.hide();
    const flow=readFlow(stamp,strips,sources);
    rotation.set(pose[3],pose[4],pose[5],'ZYX');
    const c=Math.cos(pose[5]),s=Math.sin(pose[5]);
    for(let side=0;side<2;side++){
      const prev=history[side],sign=1-2*side;
      let x,y,z,entry=0,wet=0,weight=0,reach=0;
      let leadingX,leadingY,lastImmersion=0;
      // Track the leading wetted region on each side. The water can meet
      // the chine even with the engine stopped in a steep head sea.
      for(let i=0;i<12;i++){
        const k=24*i;
        point.fromArray(hull,k+(side?15:9)).applyEuler(rotation);
        const px=pose[0]+point.x,py=pose[1]+point.y,level=surface(px,py,true);
        const depth=level-pose[2]-point.z;
        const rate=dt?(depth-prev.depth[i])/dt:0;
        prev.depth[i]=depth;
        point.fromArray(hull,k+12).applyEuler(rotation);
        // The keel can remain wet several stations aft of a dry chine.
        // Start at the intersection of the V bottom with the free surface.
        const keelX=pose[0]+point.x,keelY=pose[1]+point.y;
        const immersion=surface(keelX,keelY,true)-pose[2]-point.z;
        if(immersion<=0){
          // Interpolate the keel crossing between wet and dry stations.
          if(lastImmersion>0){
            const f=lastImmersion/(lastImmersion-immersion);
            leadingX+=f*(keelX-leadingX);leadingY+=f*(keelY-leadingY);
          }
          lastImmersion=immersion;
          continue;
        }
        lastImmersion=immersion;leadingX=keelX;leadingY=keelY;
        // Keep the inner foot on the wet V. Only the airborne part of
        // the sheet and the droplets detach at the outboard chine.
        const wetFraction=depth>=0?1:immersion/(immersion-depth);
        const fraction=wetFraction+(1-wetFraction)*Math.min(1,1.6*(support??0));
        const w=Math.min(1,immersion*5)*Math.max(.15,hull[k+4])*fraction;
        const mix=w/(weight*.4+w);
        weight=weight*.4+w;
        reach=reach*(1-mix)+mix*(fraction-wetFraction)*Math.hypot(px-keelX,py-keelY);
        x=(x??0)*(1-mix)+mix*(keelX+wetFraction*(px-keelX)-s*sign*.035);
        y=(y??0)*(1-mix)+mix*(keelY+wetFraction*(py-keelY)+c*sign*.035);
        entry=Math.max(0,entry*(1-mix)+mix*rate);
        wet=Math.max(wet,w);
      }
      if(!weight){prev.x=undefined;contacts[side].w=0;continue;}
      const j=6*side,flux=jets?.[j+5]??0;
      const rise=flux>0?jets[j+4]:0;
      const {volume,rate,advected}=flow?.[side]??{volume:wet,rate:0,advected:0};
      const entering=Math.max(0,rate);
      const outflow=Math.max(0,advected+rate);
      // Only the visible fraction of the displaced water breaks into spray.
      // Rate divided by wetted area approximates the vertical entry speed.
      const heave=entering*.24/Math.max(.3,volume);
      const impact=Math.min(4,.55*entry+.75*heave);
      const displaced=Math.min(1,volume/.38)*(1-Math.exp(-.38*outflow-.65*impact-3*flux));
      // Pressure carries much of the hull weight on plane, even when
      // displaced volume forward of midships approaches zero.
      const running=Math.min(1,1.4*(support??0))*Math.min(1,wet/.42);
      // Decay entrainment between successive 10 Hz displacement samples.
      // Fresh impacts respond faster than the aerated water clears.
      const target=1-(1-displaced)*(1-running);
      const riseSpeed=Math.min(6,Math.max(rise,(.14+.045*running)*speed)+1.1*impact);
      const continuous=prev.x!==undefined&&Math.hypot(x-prev.x,y-prev.y)<6;
      const response=(old,next,release)=>continuous?next+(old-next)*Math.exp(-dt/(next>old?.055:release)):next;
      const power=prev.power=response(prev.power,target,.48);
      const lift=prev.lift=response(prev.lift,riseSpeed,.19);
      contacts[side].set(x,y,reach,power);
      const lead=Math.max(0,c*(leadingX-x)+s*(leadingY-y));
      const inset=sign*(s*(leadingX-x)-c*(leadingY-y));
      if(power>.002)sheet.update(side,x,y,c,s,Math.max(0,speed),profiles,power,dt,reach,lead,inset);
      x-=s*sign*reach;y+=c*sign*reach;
      z=surface(x,y,true);
      if(dt&&power>.03&&prev.x!==undefined&&Math.hypot(x-prev.x,y-prev.y)<6){
        const n=Math.ceil([0,480,2800,28000][detail]*dt*power);
        const spraySpeed=Math.max(.32*speed,flux>0?Math.abs(jets[j+3]):0);
        for(let i=0;i<n;i++){
          // The inboard spray runs low along the wet V before the chine
          // throws the outer fan. Sample both along the same release line.
          const spread=running*random()**2;
          const f=(i+random())/n,travel=(random()-.57)*1.15*(1-spread)+lead*spread;
          const lateral=sign*(reach+inset)*spread;
          const forward=speed*(.18+random()*.43);
          const across=sign*(.31+random()*.66)*Math.min(7,spraySpeed+entry*.67);
          const mist=random()<.54;
          drops.emit(prev.x+f*(x-prev.x)+c*travel+s*lateral,prev.y+f*(y-prev.y)+s*travel-c*lateral,
            prev.z+f*(z-prev.z)+.05,last+f*dt,c*forward-s*across,s*forward+c*across,
            lift*(1-.72*spread)*(.27+.78*random())*(mist?1.16:1.),(mist?.017+.031*random():.002+.007*random())*(detail===1?1.45:1),
            prev.z+f*(z-prev.z),.03);
        }
      }
      prev.x=x;prev.y=y;prev.z=z;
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
  const random=sprayRandom();
  // Smooth the sampled jet in hull coordinates. Filtering world positions
  // would make the bow sheet lag behind a moving or turning pontoon.
  const shoulders=Array(4);
  let readFlow=displacementFlow(),last;
  function clear(){
    last=undefined;readFlow=displacementFlow();shoulders.fill(undefined);
    for(const sheet of sheets)sheet.hide();
    drops.clear();
  }
  function sample(time,boat,velocity,jets,stamp,strips,sources,profiles,detail){
    if(!detail||!boat||!(velocity?.[0]>0)||jets?.length!==24){clear();return;}
    if(time===last)return;
    if(last!==undefined&&(time<last||time-last>.25))clear();
    const dt=time-(last??time),speed=velocity[0],c=Math.cos(boat.z),s=Math.sin(boat.z);
    last=time;
    const flow=readFlow(stamp,strips,sources);
    for(let h=0;h<2;h++){
      const sheet=sheets[h];sheet.hide();
      if(!(flow?.[h].volume>0)){
        shoulders[2*h]=shoulders[2*h+1]=undefined;
        continue;
      }
      const {volume,rate,advected}=flow[h];
      const flux=Math.max(0,advected+rate);
      // Use a smooth transition from a glassy shoulder to a breaking lip.
      const wet=volume/(volume+.043),entry=Math.max(0,rate);
      for(let side=0;side<2;side++){
        const j=12*h+6*side,release=jets[j+5];
        const k=2*h+side,active=jets[j+4]>0&&flux>0;
        // A steady bow wave still turns water aside below the spray
        // threshold. Scale the shoulder by the fraction of flow diverted.
        const target=active?wet*(1-Math.exp(-5*flux-55*release-3*entry)):0;
        const rise=Math.min(3.5,jets[j+4]+.15*entry/volume);
        const prev=shoulders[k];
        const blend=prev?1-Math.exp(-dt/.16):1;
        const power=prev?prev.power+blend*(target-prev.power):target;
        if(power<.025){shoulders[k]=undefined;continue;}
        // Release points include clearance for ballistic drops. Start
        // the continuous water at the actual shoulder inside that gap.
        const follow=(a,b)=>prev?a+(active?blend:0)*(b-a):b;
        const beam=follow(prev?.beam,jets[j+1]-(1-2*side)*.092);
        const along=follow(prev?.along,jets[j]),lift=follow(prev?.lift,rise);
        shoulders[k]={beam,along,lift,power};
        const x=boat.x+c*along-s*beam,y=boat.y+s*along+c*beam;
        sheet.update(side,x,y,c,s,speed,profiles,power,dt,0,0,0,h);
        if(!(active&&release>0&&dt>0))continue;
        const count=Math.min(140,[0,180,650,1680][detail]*dt*power);
        const z=surface(x,y,true);
        for(let i=0;i+random()<count;i++){
          const age=dt*random(),trail=age*speed+random()*.48;
          const forward=jets[j+2]*(.5+random()),lateral=jets[j+3]*(.25+.65*random());
          const out=(1-2*side)*(.038+.135*trail);
          drops.emit(x-c*trail-s*out,y-s*trail+c*out,z+.012,time-age,c*forward-s*lateral,s*forward+c*lateral,
            lift*(.35+.74*random()),.002+.005*random(),z,.018);
        }
      }
    }
  }
  return {sample,draw:drops.draw,points:group,clear,dispose(){
    for(const sheet of sheets)sheet.dispose();
    drops.dispose();group.removeFromParent();
  }};
}
