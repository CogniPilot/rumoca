import {pageWorld,worldChannel} from './worlds.mjs';
import {mpLog,mpText} from './fleet-debug.mjs';
import {stateAction} from './fleet-state.mjs';
const openRooms=new WeakMap();

function measureTraffic(){
  const encoder=new TextEncoder(),actions=new Map();
  let started=performance.now();
  const routes={webRTC:{sent:0,received:0},local:{sent:0,received:0}};
  const harborTypes=new Set(['harbor','vessel-frames','hello','ping','pong','steer']);
  return {
    record(name,data,route,direction,count=1){
      if(!count)return;
      let bytes;
      try{
        bytes=ArrayBuffer.isView(data)||data instanceof ArrayBuffer?data.byteLength:
          encoder.encode(typeof data==='string'?data:JSON.stringify(data)).byteLength;
      }
      catch{return;}
      routes[route][direction]+=bytes*count;
      let key=name;
      if(name==='harbor-npcs'){
        if(harborTypes.has(data?.type))key+=':'+data.type;
        else if(data instanceof Uint8Array)key+=':school';
      }
      let row=actions.get(key);
      if(!row){row={name:key,sent:0,received:0,sentMessages:0,receivedMessages:0};actions.set(key,row);}
      row[direction]+=bytes*count;
      row[direction==='sent'?'sentMessages':'receivedMessages']+=count;
    },
    sample(now){
      const seconds=(now-started)*.001;
      if(seconds<1)return;
      const sample={seconds,webRTC:{...routes.webRTC},local:{...routes.local},
        actions:[...actions.values()].sort((a,b)=>b.sent+b.received-a.sent-a.received)};
      for(const totals of Object.values(routes))totals.sent=totals.received=0;
      actions.clear();started=now;
      return sample;
    }
  };
}

// Keep existing peer links while the WebRTC room rediscovers other sailors.
// The room is named within the page's world, so players in different worlds never share one.
export function joinFleetRoom(transport,config,title,callbacks,world=pageWorld()){
  const name=worldChannel(world,title);
  let bus;
  try{bus=new BroadcastChannel('ocean-web/'+config.appId+'/'+name);}catch{}
  const self=transport.selfId,local=new Map(),online=new Map(),actions=new Map(),excluded=new Set();
  let closed=false,recovery,recoverAt=Infinity,discovery,bandwidth,poseBackpressureDrops=0;
  // Normal pose traffic is 10 Hz. Leave room for habitat snapshots and
  // reliable updates while bounding gameplay handler work for each peer.
  function receive(name,action,data,meta,route){
    const link=online.get(meta.peerId)??local.get(meta.peerId);
    if(!link||!action?.onMessage)return;
    bandwidth?.record(name,data,route,'received');
    const now=performance.now();
    link.tokens=Math.min(96,(link.tokens??96)+.18*(now-(link.received??now)));
    link.received=now;
    if(link.tokens<1)return;
    link.tokens--;
    action.onMessage(data,meta);
  }
  const network=transport.joinRoom(config,name,{
    onJoinError(error){
      mpLog('JOIN ERROR',String(error?.peerId).slice(0,6)+':',mpText(error?.error??error));
      if(!closed)callbacks?.onJoinError?.(error);
    }
  });
  openRooms.set(transport,(openRooms.get(transport)??0)+1);
  mpLog('room joined as',String(self).slice(0,6),'· same-browser channel',bus?'on':'off');
  const room={
    makeAction(name,{latest=false}={}){
      const pending=new Map();
      const remote=network.makeAction(name);
      const action={
        async send(data,{target}={}){
          if(closed||excluded.has(target))return;
          if(bus&&(!target?local.size:local.has(target))){
            bandwidth?.record(name,data,'local','sent',target?1:local.size);
            post('data',target,name,data);
          }
          if(local.has(target))return;
          if(!latest){
            if(target){
              if(online.has(target))bandwidth?.record(name,data,'webRTC','sent');
              await remote.send(data,{target});
            }else if(!local.size){
              bandwidth?.record(name,data,'webRTC','sent',online.size);
              await remote.send(data);
            }else{
              const targets=[...online.keys()].filter(id=>!local.has(id));
              bandwidth?.record(name,data,'webRTC','sent',targets.length);
              await Promise.all(targets.map(id=>remote.send(data,{target:id})));
            }
            return;
          }
          // Avoid queuing stale positions or letting a slow peer stall the rest.
          const targets=target?[target]:online.keys();
          await Promise.all([...targets].map(async id=>{
            const link=online.get(id);
            if(local.has(id)||!link)return;
            if(pending.get(id)===link){
              if(name===stateAction)poseBackpressureDrops++;
              return;
            }
            pending.set(id,link);
            try{
              bandwidth?.record(name,data,'webRTC','sent');
              await remote.send(data,{target:id});
            }
            finally{if(pending.get(id)===link)pending.delete(id);}
          }));
        }
      };
      remote.onMessage=(data,meta)=>{if(!closed)receive(name,action,data,meta,'webRTC');};
      actions.set(name,action);
      return action;
    },
    recover(delay=800){
      if(closed||navigator.onLine===false)return;
      const wait=delay+Math.random()*800,deadline=performance.now()+wait;
      if(recoverAt<=deadline)return;
      recoverAt=deadline;
      clearTimeout(recovery);
      recovery=setTimeout(()=>{
        recoverAt=Infinity;
        if(closed||navigator.onLine===false)return;
        mpLog('rediscovering peers');
        transport.refreshRelaySubscriptions?.();
        room.onRecover?.();
        network.reannounce();
      },wait);
    },
    exclude(id){
      excluded.add(id);
      const link=online.get(id),hadLocal=local.delete(id);
      online.delete(id);
      link?.connection?.close();
      if(link||hadLocal)room.onPeerLeave?.(id);
    },
    measureBandwidth(enabled){
      if(enabled)bandwidth??=measureTraffic();
      else bandwidth=undefined;
    },
    async diagnostics(){
      const seen=new Set([...local.keys(),...online.keys(),...(network.getDiscoveredPeers?.()??[])]);
      const paths=await Promise.all([...seen].filter(id=>!excluded.has(id)&&(local.has(id)||online.has(id))).map(async id=>{
        if(local.has(id))return {id,transport:'BroadcastChannel'};
        const connection=online.get(id)?.connection;
        const path={id,transport:'WebRTC'};
        try{
          const stats=await connection?.getStats();
          if(!stats)return path;
          const reports=[...stats.values()];
          const selected=reports.find(row=>row.type==='transport'&&row.selectedCandidatePairId)?.selectedCandidatePairId;
          const pair=stats.get(selected)??reports.find(row=>row.type==='candidate-pair'&&row.nominated&&row.state==='succeeded');
          if(!pair)return path;
          const local=stats.get(pair.localCandidateId),remote=stats.get(pair.remoteCandidateId);
          path.transport=local?.candidateType==='relay'||remote?.candidateType==='relay'?'WebRTC via TURN':'Direct WebRTC';
          path.latencyMs=Number.isFinite(pair.currentRoundTripTime)?Math.round(pair.currentRoundTripTime*1000):undefined;
        }catch{}
        return path;
      }));
      const sockets=transport.getRelaySockets?.()??{};
      const relays=(config.relayConfig?.urls??[]).map(url=>({url,open:sockets[url]?.readyState===1}));
      return {discovered:[...seen].filter(id=>!excluded.has(id)).length,paths,relays,poseBackpressureDrops,
        bandwidth:bandwidth?.sample(performance.now())};
    },
    leave(){
      if(closed)return;
      closed=true;
      clearTimeout(recovery);
      clearTimeout(discovery);
      clearInterval(heartbeat);
      if(bus){post('bye');bus.close();}
      return Promise.resolve().then(()=>network.leave()).finally(()=>{
        const count=openRooms.get(transport)-1;
        if(count)openRooms.set(transport,count);
        else{
          openRooms.delete(transport);
          transport.closeRelaySockets?.();
        }
      });
    }
  };
  // A healthy link to one sailor says nothing about discovery of the next.
  function retryDiscovery(delay=6500){
    clearTimeout(discovery);
    if(closed)return;
    discovery=setTimeout(()=>{
      if(navigator.onLine!==false){
        if(online.size)network.reannounce();
        else room.recover(0);
      }
      retryDiscovery(online.size?60000:Math.min(30000,delay*2));
    },delay);
  }
  network.onPeerJoin=id=>{
    if(closed||online.has(id))return;
    if(excluded.has(id)){network.getPeers()[id]?.close();return;}
    mpLog('peer joined',id.slice(0,6));
    online.set(id,{connection:network.getPeers()[id]});
    if(!local.has(id))room.onPeerJoin?.(id);
  };
  network.onPeerLeave=id=>{
    if(closed||!online.has(id))return;
    mpLog('peer left',id.slice(0,6));
    const {connection}=online.get(id);
    online.delete(id);
    connection?.close();
    if(!local.has(id))room.onPeerLeave?.(id);
    room.recover();
    retryDiscovery();
  };
  function post(type,target,action,data){bus.postMessage({type,from:self,target,action,data});}
  function forgetLocal(id){
    if(!local.delete(id))return;
    mpLog('same-browser peer lost',id.slice(0,6));
    if(online.has(id))return;
    room.onPeerLeave?.(id);
    retryDiscovery();
  }
  let heartbeat;
  if(bus){
    bus.onmessage=({data:msg})=>{
      if(closed||!msg||typeof msg.from!=='string'||msg.from===self||excluded.has(msg.from)||(msg.target&&msg.target!==self))return;
      const id=msg.from;
      if(msg.type==='bye'){forgetLocal(id);return;}
      if(msg.type==='hello')post('here',id);
      if(msg.type==='hello'||msg.type==='here'||msg.type==='data'){
        const joined=!local.has(id)&&!online.has(id);
        const link=local.get(id)??{};
        link.seen=performance.now();
        local.set(id,link);
        if(joined){mpLog('same-browser peer',id.slice(0,6));room.onPeerJoin?.(id);}
        if(msg.type==='data')receive(msg.action,actions.get(msg.action),msg.data,{peerId:id},'local');
      }
    };
    heartbeat=setInterval(()=>{
      for(const [id,link] of local)if(performance.now()-link.seen>15000)forgetLocal(id);
      post('hello');
    },2500);
    post('hello');
  }
  retryDiscovery();
  return room;
}
