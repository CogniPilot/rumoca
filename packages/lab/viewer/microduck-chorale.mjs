import {duckChoirAudio,duckSeed,loadChorale,periods} from './microduck-choir-audio.mjs';

export const duckSlots=['microduck','microduck-patrol','microduck-patrol-2','microduck-patrol-3'];
const parts=['bass','tenor','alto','soprano'];
const distance=(a,b)=>Math.hypot(a.x-b.x,a.y-b.y,a.z-b.z);
const slotTime=.125; // Pollen's Conductor and Follower both expect the BLE advertising slot delay.
function validFrame(f){
  return f===null||f&&[1,2].includes(f.piece)&&Number.isInteger(f.part)&&f.part>=0&&f.part<4&&
    Number.isFinite(f.beat)&&Math.abs(f.beat)<1024&&typeof f.solo==='boolean';
}
function validRows(rows){
  return Array.isArray(rows)&&rows.length<=4&&rows.every(r=>r&&Number.isInteger(r.slot)&&r.slot>=0&&r.slot<4&&
    typeof r.caller==='boolean'&&r.position&&['x','y','z'].every(k=>Number.isFinite(r.position[k])&&Math.abs(r.position[k])<1e6)&&
    (r.beacon===null||Array.isArray(r.beacon)&&r.beacon.length>=10&&r.beacon.length<=22&&r.beacon[0]===193&&
      r.beacon.every(x=>Number.isInteger(x)&&x>=0&&x<=255))&&validFrame(r.frame))&&new Set(rows.map(r=>r.slot)).size===rows.length;
}
export function duckChoirRadio(){
  const peers=new Map();
  let channel,self='local',last=-Infinity,sent=false;
  return {peers,get self(){return self;},bind(next,id='local',ping=()=>0,member=()=>true){
    channel=next;self=id;peers.clear();last=-Infinity;sent=false;
    if(channel)channel.onMessage=(rows,{peerId})=>{
      if(next!==channel||!member(peerId)||!validRows(rows))return;
      if(!rows.length){peers.delete(peerId);return;}
      peers.set(peerId,{rows,at:performance.now()/1000,travel:Math.min(.5,(ping(peerId)??0)/2000)});
    };
  },forget(id){peers.delete(id);},publish(rows,now,connected,changed){
    if(!channel||!connected||(!rows.length&&!sent)||(!changed&&now-last<.28))return;
    last=now;sent=!!rows.length;
    void channel.send(rows).catch(()=>{});
  }};
}

function soloFrame(elapsed){
  // The manual solo is Ocean's invitation to patrolling NPCs. The robot's
  // chorale itself listens until another enabled duck is within radio range.
  const length=[0,58.706897,56.904705];
  const span=id=>length[id]+4*periods[id];
  const time=elapsed%(span(1)+span(2)),piece=time<span(2)?2:1;
  return {piece,part:3,solo:true,beat:(time-(piece===1?span(2):0))/periods[piece]-3};
}
export function microduckChorale(radio,output,signal,emitVoice,load=loadChorale){
  const places=new Map(),machines=new Map(),audio=duckChoirAudio(output,signal),activeSounds=new Set();
  let wasm,module,loading,retry=0,localDucks,lastRows='';
  function remove(id){
    const m=machines.get(id);
    wasm.machine_free(m.handle);machines.delete(id);
  }
  signal.addEventListener('abort',()=>{
    for(const id of machines.keys())remove(id);
    for(const duck of localDucks?.values()??[]){duck.setChoraleTarget(undefined);duck.setSingingMouth(0);}
    radio.publish([],performance.now()/1000,true,true);
  },{once:true});
  return {update(nowMs,ducks,leader,camera,connected,playing){
    const now=nowMs/1000;
    for(const [id,peer] of radio.peers)if(now-peer.at>3)radio.forget(id);
    const lead=playing?duckSlots.indexOf(leader):-1;
    if(lead<0&&!radio.peers.size&&!machines.size&&!localDucks)return;
    localDucks=ducks;
    const others=[];
    if(playing)for(const [owner,peer] of radio.peers){
      for(const row of peer.rows)others.push({...row,id:owner+'/'+row.slot,at:peer.at-peer.travel});
    }
    const callers=others.filter(r=>r.caller);
    const own=ducks.get(leader);
    if(lead>=0&&own)callers.push({id:radio.self+'/'+lead,position:own.subject.position});
    if(!wasm&&(callers.length||others.length)&&!loading&&now>=retry){
      loading=load(signal).then(compiled=>{
        if(!signal.aborted){module=compiled;wasm=new WebAssembly.Instance(compiled).exports;}
      }).catch(error=>{retry=now+5;if(!signal.aborted)console.warn(error);}).finally(()=>{loading=null;});
    }
    const local=[],targets=new Map();
    for(const [name,duck] of ducks){
      const pos=duck.subject.position;
      const caller=callers.filter(c=>distance(pos,c.position)<=9).sort((a,b)=>distance(pos,a.position)-distance(pos,b.position))[0];
      if(caller&&name!==leader)targets.set(name,caller);
    }
    for(const [name,place] of places)if(targets.get(name)?.id!==place.caller)places.delete(name);
    // Nearest arrivals have the innermost places. A newcomer stays outside
    // the seated ducks, including when the player takes over another robot.
    const arrivals=[...targets].filter(([name])=>!places.has(name)).sort(([a,ca],[b,cb])=>
      distance(ducks.get(a).subject.position,ca.position)-distance(ducks.get(b).subject.position,cb.position));
    for(const [name,caller] of arrivals){
      const occupied=new Set([...places.values()].filter(p=>p.caller===caller.id).map(p=>p.rank));
      const rank=duckSlots.findIndex((_,i)=>!occupied.has(i));
      places.set(name,{caller:caller.id,rank});
    }
    for(const [name,duck] of ducks){
      const slot=duckSlots.indexOf(name),id=radio.self+'/'+slot,position=duck.subject.position;
      const near=targets.get(name);
      duck.setChoraleTarget(near?.position,slot,places.get(name)?.rank);
      duck.setSingingMouth(0);
      if(!wasm||slot<0||!(slot===lead||near&&duck.seatedForChorale))continue;
      if(!machines.has(id)){
        const handle=wasm.machine_new(duckSeed(id),(nowMs+duckSeed(id))&255);
        wasm.active(handle,true,now);
        machines.set(id,{handle,started:now,beacon:null,pending:null,heardAt:new Map()});
      }
      const m=machines.get(id);
      if(m.pending&&now>=m.pending.at){m.beacon=m.pending.bytes;m.beaconAt=m.pending.at;m.pending=null;}
      local.push({id,slot,caller:slot===lead,position,beacon:m.beacon,beaconAt:m.beaconAt??now,at:now,frame:null});
    }
    for(const id of machines.keys())if(!local.some(r=>r.id===id))remove(id);
    const rows=[...local,...others];
    for(const row of local){
      const m=machines.get(row.id);
      for(const source of rows){
        if(row===source||!source.beacon||distance(row.position,source.position)>9)continue;
        // The virtual btd reports each advertisement once. Repeated beats
        // keep a peer in range; only a changed beat can discipline its clock.
        const heardAt=machines.has(source.id)?Math.max(source.beaconAt,Math.floor(now*4)/4):source.at;
        if(m.heardAt.get(source.id)===heardAt)continue;
        m.heardAt.set(source.id,heardAt);
        new Uint8Array(wasm.memory.buffer,wasm.beacon(),22).set(source.beacon);
        wasm.heard(m.handle,duckSeed(source.id),source.beacon.length,heardAt);
      }
      const ptr=wasm.tick(m.handle,now);
      const [n,part,beat,piece,joining]=new Float64Array(wasm.memory.buffer,ptr,5);
      if(n>=0)m.pending={bytes:n?Array.from(new Uint8Array(wasm.memory.buffer,wasm.beacon(),n)):null,at:now+slotTime};
      if(part>=0)row.frame={piece,part,beat,solo:false};
      else if(row.caller&&!joining&&!rows.some(r=>r!==row&&distance(row.position,r.position)<=9))row.frame=soloFrame(now-m.started);
      row.at=now;
    }
    const wire=local.map(({slot,caller,position:{x,y,z},beacon,frame})=>({slot,caller,position:{x,y,z},beacon,frame}));
    // Send changing beacons promptly. The fixed-rate heartbeat carries motion
    // and the acoustic playhead to listeners without a singer of their own.
    const signature=wire.map(r=>[r.slot,r.caller,r.beacon?.join('.'),r.frame?.piece,r.frame?.part,r.frame?.solo].join('/')).join('|');
    radio.publish(wire,now,connected,signature!==lastRows);lastRows=signature;
    activeSounds.clear();
    if(wasm&&playing)for(const row of rows){
      if(!row.frame){emitVoice?.(row.id,row.position,0);continue;}
      const f={...row.frame,beat:row.frame.beat+(now-row.at)/periods[row.frame.piece]};
      const ptr=wasm.expression(f.piece,f.part,f.beat);
      const pose=new Float64Array(wasm.memory.buffer,ptr,6);
      if(machines.has(row.id))ducks.get(duckSlots[row.slot]).setSingingMouth(pose[0],parts[f.part],pose.subarray(1,5));
      const rms=audio.update(row.id,duckSeed(row.id),f,row.position,camera,module);
      emitVoice?.(row.id,row.position,pose[5]>0?(rms??pose[5]/Math.SQRT2):0);
      activeSounds.add(row.id);
    }
    audio.stopMissing(activeSounds);
    if(!callers.length&&!rows.length)localDucks=undefined;
  }};
}
