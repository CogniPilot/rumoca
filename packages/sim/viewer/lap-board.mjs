import {playerDisplayName} from './fleet-name.mjs';
import {isCaptainName} from './captains.mjs';
import {oceanVehicles,vehicleCatalog} from './vehicle-catalog.mjs';

// Each retained finish has its own storage key so simultaneous tabs cannot
// overwrite one another's laps. Only the ten fastest per course and hull survive.
const limit=10;
const classes={Hobie16:vehicleCatalog.hobie.label,Sailboat:vehicleCatalog.sloop.label,RDD2:vehicleCatalog.drone.label,
  ...Object.fromEntries(oceanVehicles.filter(vehicle=>vehicle.role!=='boat'&&vehicle.id!=='drone').map(vehicle=>[vehicle.id,vehicle.label]))};
const feedingKinds=['shark','manta','whale'];
const boards=[...Object.keys(classes),...feedingKinds.map(kind=>kind+'-feeding')];
const feeding=board=>board.endsWith('-feeding');
const controllers={vmg:'VMG autopilot',rl:'RL policy',nmpc:'Scenario NMPC',mppi:'MPPI'};
const playerNumber=/^Player #(?:0|[1-9]\d?)$/;
const npcNumber=/^NPC #(?:0|[1-9]\d?)$/;

export function lapClock(tenths){
  return Math.floor(tenths/600)+':'+((tenths%600)/10).toFixed(1).padStart(4,'0');
}

export function fleetFinishes(){
  const pending=new Map(),results=new Map();
  function valid(heat,at){return Number.isFinite(heat)&&Number.isFinite(at)&&at>heat&&at-heat<3600;}
  function propose(heat,at,id,name,now){
    if(!valid(heat,at)||results.has(heat))return;
    const prior=pending.get(heat);
    if(!prior||at<prior.at||at===prior.at&&id<prior.id)
      pending.set(heat,{heat,at,id,name,since:prior?.since??now});
  }
  function accept(heat,at,name){
    if(!valid(heat,at)||typeof name!=='string'||name.length>40||results.has(heat))return false;
    if(!playerNumber.test(name)&&!npcNumber.test(name)&&!isCaptainName(name)&&!playerDisplayName(name)&&
      name!=='Player'&&name!=='NPC'&&!/^NPC [1-5]$/.test(name))return false;
    results.set(heat,{heat,at,name});pending.delete(heat);
    if(results.size>8)results.delete(Math.min(...results.keys()));
    return true;
  }
  return {
    propose,accept,get:heat=>results.get(heat),history:()=>Array.from(results.values()),
    settle(now,delay,announce){
      for(const {heat,at,name,since} of pending.values()){
        if(now-since>=delay&&accept(heat,at,name))announce(heat,at,name);
      }
    },
    clear(){pending.clear();results.clear();}
  };
}
function valid(row,hull){
  if(!row||typeof row.id!=='string'||(feeding(hull)?!Number.isSafeInteger(row.count)||row.count<0:!Number.isSafeInteger(row.tenths)||row.tenths<=0))return false;
  if(row.policyName!==undefined&&(typeof row.policyName!=='string'||!row.policyName||row.policyName.length>96))return false;
  const npc=/^npc-([1-5])-\d{1,15}-(?:[a-f0-9]{16}|-?\d{1,15})$/.exec(row.id);
  if(npc)return hull==='Hobie16'&&(npcNumber.test(row.captain)||row.captain==='NPC '+npc[1]);
  return /^[a-f0-9]{32}$/.test(row.id)&&(row.captain==='You'||playerNumber.test(row.captain)||isCaptainName(row.captain)||Boolean(playerDisplayName(row.captain)));
}
function compare(a,b){
  return a.tenths-b.tenths || (a.id<b.id?-1:a.id>b.id?1:0);
}
export function lapTable(storage,scope,hull){
  const prefix='ocean.laps.v1.TRI1.'+encodeURIComponent(scope)+'.'+hull+'.';
  let rows=[];
  function read(){
    try{
      for(let i=0;i<storage.length;i++){
        const key=storage.key(i);
        if(!key?.startsWith(prefix))continue;
        let row;
        try{row=JSON.parse(storage.getItem(key));}catch{continue;}
        if(valid(row,hull)&&key===prefix+row.id&&!rows.some(r=>r.id===row.id))rows.push(row);
      }
    }catch{/* Storage may be unavailable in private browsing. */}
    trim();
  }
  function trim(){
    rows.sort(feeding(hull)?(a,b)=>b.count-a.count||a.id.localeCompare(b.id):compare);
    for(const row of rows.splice(limit)){
      try{storage.removeItem(prefix+row.id);}catch{}
    }
  }
  function add(batch){
    if(!Array.isArray(batch)||batch.length>limit)return false;
    const before=rows.slice();
    for(const row of batch){
      if(!valid(row,hull))continue;
      const current=rows.findIndex(r=>r.id===row.id);
      if(current>=0&&(!feeding(hull)||row.count<=rows[current].count))continue;
      const entry={id:row.id,captain:row.captain,
        ...(feeding(hull)?{count:row.count}:{tenths:row.tenths}),...(Object.hasOwn(controllers,row.controller)?{controller:row.controller}:{}),
        ...(row.policyName?{policyName:row.policyName}:{})};
      if(current<0)rows.push(entry);else rows[current]=entry;
    }
    trim();
    for(const row of rows){
      if(!before.includes(row)){
        try{storage.setItem(prefix+row.id,JSON.stringify(row));}catch{}
      }
    }
    return rows.some((row,i)=>row!==before[i]);
  }
  read();
  return {
    reload(){rows=[];read();},
    clear(){
      for(const row of rows){try{storage.removeItem(prefix+row.id);}catch{}}
      rows=[];
    },
    add,prefix,
    get rows(){return rows.slice();}
  };
}

// Count changes to the habitat authority's cumulative score on its own clock.
export function rollingFeedingScore(){
  let last,queue=[],count=0,best=0;
  function reset(){last=undefined;queue=[];count=best=0;}
  return {
    reset,
    sample(time,total,eligible){
      if(!eligible||!Number.isFinite(time)||!Number.isSafeInteger(total)||total<0){reset();return;}
      if(last&&(time<last.time||total<last.total))reset();
      const caught=last?total-last.total:0;
      last={time,total};
      while(queue.length&&queue[0].time<=time-300)count-=queue.shift().caught;
      if(caught){queue.push({time,caught});count+=caught;}
      const improved=count>best;
      if(improved)best=count;
      return {count,best,improved};
    }
  };
}

// A Regatta instance samples only one continuously controlled trajectory.
// Re-seed at the first position of each seat and after discontinuities so a
// change of vehicle cannot become a gate crossing.
export function controlledRace(create){
  let key,pending,model,previous,nextAttempt=0,generation=0;
  function reset(){
    if(key===undefined&&!pending&&!model)return;
    generation++;model?.close();model=undefined;pending=undefined;previous=undefined;key=undefined;nextAttempt=0;
  }
  return {reset,get generation(){return generation;},
    sample(id,position,time,utc,start,course,trajectoryTime=time,gateEnds,courseState){
      if(!position||!Number.isFinite(position[0])||!Number.isFinite(position[1])||!Number.isFinite(time)||!Number.isFinite(utc)){
        if(key!==undefined)reset();return;
      }
      const [east,north]=position,dt=previous?time-previous.time:0;
      if(id!==key||previous&&(dt<0||trajectoryTime<previous.trajectoryTime||Math.hypot(east-previous.east,north-previous.north)>12+80*Math.min(dt,.5))){
        reset();key=id;
      }
      if(!model){
        if(!pending&&time>=nextAttempt){
          const ticket=generation;
          previous={time,trajectoryTime,east,north};
          const gate=gateEnds?{courseGateEnds:gateEnds()}:{};
          pending=create({east,north,utc,raceStart:start,coursePoints:course(),...courseState?.()},gate).then(loaded=>{
            if(generation!==ticket){loaded.close();return;}
            model=loaded;pending=undefined;
          }).catch(error=>{
            if(generation!==ticket)return;
            pending=undefined;nextAttempt=time+5;console.error('Race committee',error);
          });
        }
        return;
      }
      if(dt>=.049){
        model.set('east',east);model.set('north',north);model.set('utc',utc);
        model.set('raceStart',start);model.set('coursePoints',course());
        if(gateEnds&&model.has('courseGateEnds'))model.set('courseGateEnds',gateEnds());
        if(courseState)for(const [name,value] of Object.entries(courseState()))model.set(name,value);
        model.advance(Math.min(dt,.1));previous={time,trajectoryTime,east,north};
      }
      return model;
    }
  };
}

export function lapLeaderboard(hull,roomName,panel,signal){
  let storage;
  try{storage=window.localStorage;}catch{}
  const details=panel.querySelector('#bestLaps');
  let courseScope='';
  const scope=(base,kind)=>!courseScope||feeding(kind)?base:base+'/course/'+courseScope;
  const personalTables=()=>new Map(boards.map(kind=>[kind,lapTable(storage,scope('personal',kind),kind)]));
  let personal=personalTables();
  const epochKey=name=>'ocean.laps.epoch.v1.'+encodeURIComponent(name);
  function storedEpoch(name){
    let epoch;
    try{epoch=Number(storage?.getItem(epochKey(name)));}catch{}
    return Number.isSafeInteger(epoch)&&epoch>0?epoch:0;
  }
  const roomTables=(name,epoch)=>new Map(boards.map(kind=>[
    kind,lapTable(storage,scope(epoch?'room-reset/'+epoch+'/'+name:'room/'+name,kind),kind)]));
  let roomEpoch=storedEpoch(roomName),room=roomTables(roomName,roomEpoch);
  let channel;
  let acceptPeer,host;
  const clear=details.querySelector('#clearRoomLeaderboard');
  const finished=new Set();
  const feedingIds=new Map(),feedingBests=new Map();
  function feedingId(kind,policyName){
    const key='ocean.feeding.v1.'+kind+'.'+encodeURIComponent(policyName??'');
    if(!feedingIds.has(key)){
      let id;
      try{id=storage?.getItem(key);}catch{}
      if(!/^[a-f0-9]{32}$/.test(id??'')){
        id=crypto.randomUUID().replaceAll('-','');
        try{storage?.setItem(key,id);}catch{}
      }
      feedingIds.set(key,id);
    }
    return feedingIds.get(key);
  }
  function bestKey(id){return 'ocean.feeding.best.v1.'+(channel?'room.'+encodeURIComponent(roomName)+(roomEpoch?'.'+roomEpoch:''):'personal')+'.'+id;}
  function localFeedingBest(id){
    const key=bestKey(id);
    if(!feedingBests.has(key)){
      let value=0;
      try{value=Number(storage?.getItem(key));}catch{}
      feedingBests.set(key,Number.isSafeInteger(value)&&value>0?value:0);
    }
    return feedingBests.get(key);
  }
  const selection=details.querySelector('select');
  selection.replaceChildren();
  for(const board of boards){
    const name=classes[board.replace(/-feeding$/,'')];
    selection.add(new Option(name+(feeding(board)?' · Best 5 min feeding':' · Lap time'),board));
  }
  selection.value=hull;selection.onchange=render;
  const heading=details.querySelector('small'),list=details.querySelector('ol'),empty=details.querySelector('p');
  function render(){
    const board=selection.value||hull;
    const rows=(channel?room:personal).get(board).rows;
    heading.textContent=channel?'Room '+roomName:'This device';
    empty.textContent=feeding(board)?'No feeding scores yet.':'No finished laps yet.';
    list.replaceChildren();
    for(const row of rows){
      const item=document.createElement('li'),time=document.createElement('time'),label=document.createElement('span');
      label.textContent=channel||row.id.startsWith('npc-')?(isCaptainName(row.captain)?'Player':row.captain):'You';
      if(row.policyName||row.controller)label.append(' · '+(row.policyName??controllers[row.controller]));
      time.textContent=feeding(board)?row.count+' caught':lapClock(row.tenths);
      item.append(label,time);
      list.append(item);
    }
    empty.hidden=rows.length>0;
    list.hidden=rows.length===0;
  }
  function send(target){
    if(!channel)return;
    for(const [boat,table] of room){
      const rows=table.rows;
      if(rows.length)channel.send({boat,rows,epoch:roomEpoch,course:courseScope||undefined},target?{target}:undefined).catch(()=>{});
    }
  }
  const requests=new Map();
  function connect(action,name=roomName,hasPeer,roomHost){
    if(name!==roomName){roomName=name;roomEpoch=storedEpoch(name);room=roomTables(name,roomEpoch);}
    if(action!==channel)requests.clear();
    if(action!==channel)finished.clear();
    channel=action;acceptPeer=hasPeer;host=roomHost;
    if(!action)clear.hidden=true;
    if(action)action.onMessage=(packet,{peerId})=>{
      if(channel!==action||!acceptPeer(peerId)||(packet?.epoch??0)!==roomEpoch||(packet?.course??'')!==courseScope)return;
      if(packet?.request===true&&host()){
        const now=performance.now();
        if(now-(requests.get(peerId)??-Infinity)<1000)return;
        requests.set(peerId,now);send(peerId);return;
      }
      const table=room.get(packet?.boat);
      if(table?.add(packet.rows)&&packet.boat===selection.value)render();
    };
    render();
  }
  function setRoomEpoch(epoch,owner){
    if(!channel||epoch<=roomEpoch)return;
    for(const table of room.values())table.clear();
    roomEpoch=epoch;
    try{storage?.setItem(epochKey(roomName),String(epoch));}catch{}
    room=roomTables(roomName,roomEpoch);
    render();
    if(owner)channel.send({request:true,epoch,course:courseScope||undefined},{target:owner}).catch(()=>{});
  }
  function observe(stage,seconds,captain,eligible=true,policyName){
    const entered=stage===5&&!finished.has(hull);
    if(stage===5)finished.add(hull);else finished.delete(hull);
    if(!entered||!eligible)return;
    const bytes=crypto.getRandomValues(new Uint8Array(16));
    const id=Array.from(bytes,b=>b.toString(16).padStart(2,'0')).join('');
    const row={id,captain:captain||'You',tenths:Math.round(seconds*10),policyName};
    record(hull,row);
  }
  function record(boat,row){
    if(!valid(row,boat))return;
    const updated=!channel&&personal.get(boat).add([row]);
    const shared=channel&&room.get(boat).add([row]);
    if(shared)send();
    if((updated||shared)&&boat===selection.value)render();
  }
  function observeNpc(number,vessel,status,name){
    // Peers and refreshed tabs can observe the same finish. Use the
    // synchronized vessel identity and scheduled heat to keep one entry.
    const spawn=vessel.raceId??Math.round(vessel.started*1000);
    const id='npc-'+number+'-'+status.heatStart+'-'+spawn;
    record('Hobie16',{id,captain:name,controller:vessel.controller??'vmg',policyName:vessel.policyName,tenths:Math.round(status.lapTime*10)});
  }
  window.addEventListener('storage',event=>{
    if(event.key===null)feedingBests.clear();else feedingBests.delete(event.key);
    for(const table of [...personal.values(),...room.values()]){
      if(event.key===null||event.key.startsWith(table.prefix)){
        // Rebuild from the settled storage contents, including deletions.
        table.reload();
        render();
      }
    }
  },{signal});
  render();
  return {connect,send,observe,observeNpc,setRoomEpoch,get roomEpoch(){return channel?roomEpoch:0;},
    setCourse(id){
      if(id===courseScope)return;
      courseScope=id;
      personal=personalTables();room=roomTables(roomName,roomEpoch);
      finished.clear();
      render();send();
    },
    setClearHandler(handler){
      clear.hidden=!handler;
      clear.onclick=handler?()=>{
        if(window.confirm('Clear all lap times and feeding scores for this room?'))handler();
      }:null;
    },
    recordFeeding(kind,count,captain,policyName){
      if(!feedingKinds.includes(kind)||!Number.isSafeInteger(count)||count<=0)return;
      const id=feedingId(kind,policyName);
      if(count<=localFeedingBest(id))return;
      const key=bestKey(id);feedingBests.set(key,count);
      try{storage?.setItem(key,String(count));}catch{}
      record(kind+'-feeding',{id,captain:captain||'You',count,policyName});
    },
    bestFeeding(kind,policyName){
      const id=feedingId(kind,policyName);
      return localFeedingBest(id);
    },
    select(kind){if(classes[kind]&&hull!==kind){hull=kind;selection.value=kind;render();}}
  };
}
