import {addSpawnedModel} from './model-spawn.mjs';
import {createProfiledWorker} from './worker-profile.mjs';
import {validName,validPose,validVisual} from './fleet-repository-catalog.mjs';

const limit=3;
const stepIntervalMs=80;
const validId=id=>typeof id==='string'&&/^[a-f0-9-]{36}$/.test(id);
function body(T,row,scene){
  const group=new T.Group();
  group.name=row.name;
  for(const part of row.visual){
    const geometry=part.shape==='box'?new T.BoxGeometry():part.shape==='sphere'?new T.SphereGeometry(.5,16,12):new T.CylinderGeometry(.5,.5,1,20);
    if(part.shape==='cylinder')geometry.rotateX(Math.PI/2);
    const mesh=new T.Mesh(geometry,new T.MeshStandardMaterial({color:part.color}));
    mesh.scale.fromArray(part.size);mesh.position.fromArray(part.offset);
    group.add(mesh);
  }
  addSpawnedModel(scene,group);
  return group;
}
export function fleetRepositoryModels(T,initialScene,npc,hasPeers,isMember){
  let scene=initialScene,roster,motion,owner,nextRoster=0,nextStep=0,generation=0;
  const rows=new Map();
  function apply(row,pose){
    row.pose=pose;
    row.group.position.fromArray(pose);
    row.group.rotation.set(pose[3],pose[4],pose[5],'ZYX');
  }
  function remove(id){
    const row=rows.get(id);
    if(!row)return;
    rows.delete(id);
    clearTimeout(row.watchdog);
    row.cancel?.(Error('Model removed'));
    row.worker?.terminate();
    row.group?.removeFromParent();
    row.group?.traverse(object=>{object.geometry?.dispose();object.material?.dispose();});
  }
  function clear(){generation++;for(const id of rows.keys())remove(id);}
  function sync(target){
    if(!roster||!npc.host||!hasPeers())return;
    const list=Array.from(rows.values()).filter(row=>row.group).map(({id,name,visual,pose})=>({id,name,visual,pose}));
    roster.send(list,{target}).catch(()=>{});
  }
  function connect(room){
    clear();owner=npc.owner;nextRoster=0;nextStep=0;
    roster=motion=null;
    if(!room)return;
    const active=roster=room.makeAction('model-roster');
    motion=room.makeAction('model-poses',{latest:true});
    const permitted=id=>active===roster&&!npc.host&&npc.owner===id&&isMember(id);
    active.onMessage=(list,{peerId})=>{
      if(!permitted(peerId)||!Array.isArray(list)||list.length>limit||
        !list.every(r=>r&&validId(r.id)&&validName(r.name)&&validVisual(r.visual)&&validPose(r.pose)))return;
      if(owner!==peerId){clear();owner=peerId;}
      const ids=new Set(list.map(r=>r.id));
      if(ids.size!==list.length)return;
      for(const id of rows.keys())if(!ids.has(id))remove(id);
      for(const item of list){
        let row=rows.get(item.id);
        if(!row){row={id:item.id,name:item.name,group:body(T,item,scene)};rows.set(item.id,row);}
        apply(row,item.pose);
      }
    };
    motion.onMessage=(poses,{peerId})=>{
      if(!permitted(peerId)||owner!==peerId||!Array.isArray(poses)||poses.length>limit)return;
      for(const packet of poses){
        if(!Array.isArray(packet)||packet.length!==2||!validPose(packet[1]))continue;
        const row=rows.get(packet[0]);
        if(row?.group)apply(row,packet[1]);
      }
    };
  }
  const canHost=()=>Boolean(roster&&npc.host);
  async function spawn(model,sources,position,onError){
    if(!canHost()||rows.size>=limit)throw Error('The host can spawn up to '+limit+' repository models.');
    if(npc.owner!==owner){clear();owner=npc.owner;}
    const worker=createProfiledWorker(new URL('./fleet-repository-worker.mjs',import.meta.url),'Repository · '+model.name);
    const id=crypto.randomUUID();
    const row={id,name:model.name,visual:model.visual,worker,busy:true,time:0,epoch:undefined};
    rows.set(id,row);
    await new Promise((resolve,reject)=>{
      row.cancel=reject;
      function fail(reason){
        const started=Boolean(row.group);
        if(!started)reject(reason);
        remove(id);sync();
        if(started)onError(reason);
      }
      row.fail=fail;
      row.watchdog=setTimeout(()=>fail(Error('Model compiler timed out.')),120000);
      worker.onerror=event=>fail(Error(event.message||'Model worker failed.'));
      worker.onmessage=({data})=>{
        if(rows.get(id)!==row)return;
        if(!canHost())return fail(Error('Room host changed.'));
        if(data.error||!validPose(data.pose)||!Number.isFinite(data.time))return fail(Error(data.error||'Invalid model pose.'));
        clearTimeout(row.watchdog);
        const first=!row.group;
        const pose=data.pose.map((value,i)=>i<3?position[i]+value:value);
        if(!validPose(pose))return fail(Error('Model moved outside the supported world coordinates.'));
        if(first)row.group=body(T,row,scene);
        row.dirty ||= first||pose.some((value,i)=>value!==row.pose[i]);
        apply(row,pose);row.time=data.time;row.busy=false;
        if(first){row.cancel=undefined;sync();resolve();}
      };
      worker.postMessage({...sources,model:{className:model.className,pose:model.pose}});
    });
    return id;
  }
  function frame(now,time){
    if(!roster)return;
    if(owner!==npc.owner){clear();owner=npc.owner;nextRoster=0;}
    if(!npc.host||!rows.size)return;
    if(now>=nextRoster){sync();nextRoster=now+3000;}
    if(now<nextStep||!Number.isFinite(time))return;
    nextStep=now+stepIntervalMs;
    const poses=[];
    for(const row of rows.values()){
      if(!row.group)continue;
      if(row.epoch===undefined||time<row.epoch)row.epoch=time-row.time;
      const target=Math.min(time-row.epoch,row.time+.5);
      if(!row.busy&&target>row.time+1e-6){
        row.busy=true;
        row.watchdog=setTimeout(()=>row.fail(Error('Model exceeded its step budget.')),5000);
        row.worker.postMessage({time:target,budgetMs:stepIntervalMs});
      }
      if(row.dirty){poses.push([row.id,row.pose]);row.dirty=false;}
    }
    if(poses.length&&hasPeers())motion.send(poses).catch(()=>{});
  }
  return {connect,sync,frame,spawn,canHost,attachScene(next){scene=next;for(const row of rows.values())if(row.group)scene.add(row.group);},
    get generation(){return generation;},get instances(){return Array.from(rows.values(),r=>[r.id,r.name]);},
    despawn(id){if(canHost()){remove(id);sync();}}};
}
