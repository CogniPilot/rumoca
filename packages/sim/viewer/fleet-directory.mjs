import {validRoomName} from './vendor/names.js';

import {defaultDiscoveryRelays,fleetNetwork} from './fleet-network.mjs';
import {pageWorld,worldChannel,worldProtocol} from './worlds.mjs';

export const fleetRelays=defaultDiscoveryRelays;
export const publicRoom='regatta';
export const namedRoomId=value=>typeof value==='string'&&/^fleet-[op]-[a-f0-9]{32}$/.test(value);
export const privateRoom=value=>namedRoomId(value)&&value.startsWith('fleet-p-');
export const validFleetRoom=value=>namedRoomId(value)||validRoomName(value);
export const createNamedRoom=locked=>'fleet-'+(locked?'p':'o')+'-'+crypto.randomUUID().replaceAll('-','');

// Restore listing responsibility only on a reload of the hosting tab. A guest
// following the same URL still waits for the original host.
export function restoreFleetHost(named){
  try{
    const key='ocean-web-hosted-room';
    if(named&&performance.getEntriesByType('navigation')[0]?.type==='reload'&&sessionStorage.getItem(key)===named.id)
      named.host=true;
    if(named?.host)sessionStorage.setItem(key,named.id);
    else sessionStorage.removeItem(key);
  }catch{}
}

export async function namedRoomChannel(id,password){
  if(!namedRoomId(id))throw Error('Invalid server invitation');
  if(!privateRoom(id))return id;
  if(typeof password!=='string'||!password.length||password.length>128)throw Error('Enter the server password.');
  const text=new TextEncoder();
  const key=await crypto.subtle.importKey('raw',text.encode(password),'PBKDF2',false,['deriveBits']);
  const bits=await crypto.subtle.deriveBits({
    name:'PBKDF2',salt:text.encode('ocean-web/'+id),iterations:310000,hash:'SHA-256'
  },key,256);
  return 'locked-'+Array.from(new Uint8Array(bits),byte=>byte.toString(16).padStart(2,'0')).join('');
}

export function publicChannel(number){
  return number===1?publicRoom:'regatta/fleet/'+number;
}

// Public relay messages and same-browser announcements carry occupancy hints only.
// A configured seat service supplies authoritative occupancy and admission instead.
// The directory is kept per world: a page lists and announces only its own world's servers.
export function observeDirectory({signal,onList,getFleet,onStatus,network=fleetNetwork(),world=pageWorld()}){
  const topic=worldChannel(world,network.signaling==='torrent'?'ocean-web-tracker-fleets-v1':'ocean-web-public-fleets-v1');
  // A listing carries its world's protocol id, read once when this page announces a server.
  const protocol=getFleet?worldProtocol(world):undefined;
  const active=new Map(),sockets=new Set(),relays=network.discoveryRelays;
  const listening=new Set(),pending=new Map(),confirmed=new Map();
  const started=Date.now();
  let bus,events,lastAnswer=-Infinity,previousStatus;
  function report(){
    if(!onStatus||signal.aborted)return;
    let message='';
    const starting=Date.now()-started<8000;
    if(!globalThis.crypto?.subtle)message='Open the game over HTTPS to use remote server discovery.';
    else if(!relays.length)message='No server directory relays configured. Check Network settings.';
    else if(onList){
      if(!listening.size)message=starting?'Connecting to the server directory…':'No directory relay has confirmed the search. Check Network settings.';
    }else if(getFleet?.()){
      const acknowledged=[...confirmed.values()].some(time=>Date.now()-time<35000);
      if(acknowledged)message='A discovery relay accepted this server listing.';
      else message=starting?'Publishing server listing…':'Server listing unconfirmed. Check Network settings or share the room QR.';
    }
    if(message!==previousStatus){previousStatus=message;onStatus(message);}
  }
  function render(){
    const now=Date.now();
    for(const [n,row] of active)if(now-row.time>35000)active.delete(n);
    onList?.([...active.values()]);
  }
  function send(message,only){
    if(signal.aborted)return;
    if(!only)bus?.postMessage(message);
    if(events&&sockets.size)void events.createEvent(topic,JSON.stringify(message)).then(wire=>{
      if(signal.aborted)return;
      const eventId=getFleet&&message!=='list'?JSON.parse(wire)[1].id:null;
      for(const socket of only?[only]:sockets)if(socket.readyState===1){
        if(eventId)pending.set(socket,eventId);
        socket.send(wire);
      }
    }).catch(()=>{});
  }
  function announce(only){
    const fleet=getFleet?.();
    if(!fleet)return;
    lastAnswer=Date.now();
    void protocol.then(id=>send({...fleet,protocol:id},only)).catch(()=>{});
  }
  function receive(row){
    if(row==='list'){
      if(Date.now()-lastAnswer>1200)announce();
      return;
    }
    if(!onList||!Number.isInteger(row?.count)||row.count<1||row.count>10)return;
    const named=namedRoomId(row.id);
    if(named?!validRoomName(row.name):!Number.isSafeInteger(row.fleet)||row.fleet<1||row.fleet>1000000)return;
    const key=named?row.id:row.fleet;
    if(!active.has(key)&&active.size>=128)return;
    const entry=named?{id:row.id,name:row.name.trim()}:{fleet:row.fleet};
    active.set(key,{...entry,count:row.count,protocol:typeof row.protocol==='string'&&row.protocol.length<=256?row.protocol:undefined,time:Date.now()});render();
  }
  try{bus=new BroadcastChannel(topic);bus.onmessage=e=>receive(e.data);}catch{}
  function refresh(){
    if(onList){render();send('list');}
    else announce();
    report();
  }
  const timer=setInterval(refresh,12000),timers=new Set();
  signal.addEventListener('abort',()=>{
    clearInterval(timer);for(const t of timers)clearTimeout(t);
    bus?.close();for(const s of sockets)s.close();sockets.clear();
  },{once:true});
  function connect(address){
    if(signal.aborted)return;
    let socket;
    try{socket=new WebSocket(address);}catch{return;}
    sockets.add(socket);
    socket.onopen=()=>{
      if(signal.aborted)return;
      socket.send(events.subscribe('fleets',topic));
      if(onList)send('list',socket);else announce(socket);
    };
    socket.onmessage=e=>{
      if(typeof e.data!=='string'||e.data.length>2048)return;
      try{
        const [kind,id,event]=JSON.parse(e.data);
        if(kind==='OK'&&pending.get(socket)===id){
          pending.delete(socket);
          if(event===true)confirmed.set(socket,Date.now());else confirmed.delete(socket);
          report();return;
        }
        if(id==='fleets'&&kind==='CLOSED'){listening.delete(socket);report();socket.close();return;}
        if(id==='fleets'&&(kind==='EOSE'||kind==='EVENT')&&!listening.has(socket)){listening.add(socket);report();}
        if(kind==='EVENT'&&id==='fleets'&&event.tags?.some(tag=>tag[0]==='x'&&tag[1]===topic)&&
          Math.abs(Date.now()/1000-event.created_at)<150)receive(JSON.parse(event.content));
      }catch{}
    };
    socket.onclose=()=>{
      sockets.delete(socket);listening.delete(socket);confirmed.delete(socket);pending.delete(socket);report();
      if(!signal.aborted){const t=setTimeout(()=>{timers.delete(t);connect(address);},15000);timers.add(t);}
    };
  }
  function resume(){if(!document.hidden)refresh();}
  document.addEventListener('visibilitychange',resume,{signal});
  window.addEventListener('online',refresh,{signal});
  refresh();
  if(relays.length&&globalThis.crypto?.subtle)void import('./vendor/trystero.mjs').then(module=>{
    events=module;if(!signal.aborted)for(const address of relays)connect(address);
  }).catch(()=>{});
}
