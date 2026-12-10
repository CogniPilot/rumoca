import {mpLog} from './fleet-debug.mjs';
const settingKey='ocean-web-network-v1';
export const defaultDiscoveryRelays=Object.freeze([
  'wss://relay.primal.net','wss://relay.ditto.pub','wss://relay.nostr.net','wss://yabu.me/v2'
]);
const defaults={
  signaling:'nostr',discoveryRelays:defaultDiscoveryRelays,torrentTrackers:[],
  stunServers:['stun:stun.l.google.com:19302','stun:stun.cloudflare.com:3478'],
  turnProviders:[],allowRelayFallback:true,useLegacyServices:false
};
export const fleetNetworkChanges=new EventTarget();

// Why this browser cannot play multiplayer, in the player's words, or null when it can. Each cause
// has its own message: a player told to use HTTPS who already is, or a WebRTC browser whose WebRTC an
// IT policy turned off, cannot act on a message about the other cause.
export function multiplayerUnavailable(){
  if(!globalThis.isSecureContext)return 'Open this copy over HTTPS or localhost to use multiplayer.';
  if(typeof RTCPeerConnection!=='function')
    return 'Multiplayer needs WebRTC, which is turned off in this browser, often by a setting or an IT policy.';
  if(!globalThis.crypto?.subtle)return 'Multiplayer needs Web Crypto, which this browser does not provide.';
  return null;
}
const iceHost='(?:[a-z0-9.-]+|\\[[a-f0-9:]+\\])(?::[0-9]{1,5})?';
const stunAddress=new RegExp('^stun:('+iceHost+')$','i');
const turnAddress=new RegExp('^turn(s?):('+iceHost+')(?:\\?transport=(udp|tcp))?$','i');

function validIceHost(host){
  try{return new URL('https://'+host).port!=='0';}catch{return false;}
}

function endpoint(value,secure,insecure){
  if(typeof value!=='string'||value.length>512)throw Error('Enter a valid network endpoint.');
  const url=new URL(value);
  const loopback=['localhost','127.0.0.1','[::1]'].includes(url.hostname);
  if((url.protocol!==secure&&!(loopback&&url.protocol===insecure))||url.username||url.password||url.search||url.hash)
    throw Error('Use '+secure+' endpoints without credentials, queries or fragments. Plain connections are allowed on localhost.');
  return url.href;
}

function addresses(values,parse,max){
  if(!Array.isArray(values)||values.length>max)throw Error('Enter a list of at most '+max+' endpoints.');
  return [...new Set(values.map(parse))];
}

export function normalizeFleetNetwork(input={}){
  if(!input||typeof input!=='object'||Array.isArray(input))throw Error('Enter a JSON object.');
  const config={...defaults,...input};
  if(!['nostr','torrent'].includes(config.signaling))throw Error('Signaling must be nostr or torrent.');
  const discoveryRelays=addresses(config.discoveryRelays,value=>endpoint(value,'wss:','ws:'),12);
  const torrentTrackers=addresses(config.torrentTrackers,value=>endpoint(value,'wss:','ws:'),8);
  const stunServers=addresses(config.stunServers,value=>{
    const match=typeof value==='string'&&value.length<=256&&stunAddress.exec(value);
    if(!match||!validIceHost(match[1]))
      throw Error('Use stun: addresses for STUN servers.');
    return value;
  },8);
  const turnProviders=addresses(config.turnProviders,value=>endpoint(value,'https:','http:'),6);
  if(typeof config.allowRelayFallback!=='boolean'||typeof config.useLegacyServices!=='boolean')
    throw Error('The relay and legacy flags must be true or false.');
  return {signaling:config.signaling,discoveryRelays,torrentTrackers,stunServers,turnProviders,
    allowRelayFallback:config.allowRelayFallback,useLegacyServices:config.useLegacyServices};
}

let current=normalizeFleetNetwork(),hasLocalConfig=false,hostConfig;
let suggestions=new Set();
try{
  const saved=localStorage.getItem(settingKey);
  if(saved){current=normalizeFleetNetwork(JSON.parse(saved));hasLocalConfig=true;}
  suggestions=new Set(normalizeFleetNetwork({discoveryRelays:JSON.parse(localStorage.getItem(settingKey+'-suggestions')??'[]')}).discoveryRelays);
}catch{}
export const fleetNetwork=()=>current;

export function loadHostFleetNetwork(){
  if(hasLocalConfig)return Promise.resolve();
  return hostConfig??=(async()=>{
    try{
      const address=new URL('./network-config.json',import.meta.url);
      const response=await fetch(address,{signal:AbortSignal.timeout(1200),cache:'no-cache'});
      if(response.ok){
        const config=normalizeFleetNetwork(await response.json());
        if(!hasLocalConfig)current=config;
      }
    }catch{}
  })();
}

export function suggestFleetRelays(values){
  if(!Array.isArray(values)||values.length>12)return;
  let changed=false;
  for(const value of values){
    if(suggestions.size>=12)break;
    try{
      const address=endpoint(value,'wss:');
      if(current.discoveryRelays.includes(address)||suggestions.has(address))continue;
      suggestions.add(address);changed=true;
    }catch{}
  }
  if(changed)try{localStorage.setItem(settingKey+'-suggestions',JSON.stringify([...suggestions]));}catch{}
}

function hostFleetService(kind){
  const address=globalThis.document?.querySelector?.('meta[name="ocean-'+kind+'-endpoint"]')?.content;
  if(!address)return undefined;
  try{return endpoint(address,'https:','http:');}catch{return undefined;}
}

export function legacyFleetService(kind,config=fleetNetwork()){
  return config.useLegacyServices?hostFleetService(kind):undefined;
}

function fleetTurnProviders(config){
  if(!config.allowRelayFallback)return [];
  if(config.turnProviders.length)return config.turnProviders;
  const address=hostFleetService('turn');
  return address?[address]:[];
}

export function fleetSignaling(config){
  const relays=config.signaling==='torrent'?config.torrentTrackers:config.discoveryRelays;
  mpLog('signaling',config.signaling,'· relays',relays.map(url=>new URL(url).host).join(' ')||'NONE','· STUN',config.stunServers.length,
    '· TURN providers',fleetTurnProviders(config).length,'· relay fallback',config.allowRelayFallback?'on':'off');
  return config.signaling==='torrent'?import('./vendor/trystero-torrent.mjs'):import('./vendor/trystero.mjs');
}

const turnList=iceServers=>Array.isArray(iceServers)?iceServers.slice(0,12).flatMap(server=>{
  if(typeof server?.username!=='string'||!server.username||server.username.length>512||
    typeof server.credential!=='string'||!server.credential||server.credential.length>512)return [];
  const urls=[].concat(server.urls).slice(0,8).filter(url=>{
    const match=typeof url==='string'&&url.length<=512&&turnAddress.exec(url);
    return match&&validIceHost(match[2])&&!(match[1]&&match[3]?.toLowerCase()==='udp');
  });
  return urls.length?[{urls,username:server.username,credential:server.credential}]:[];
}):[];

export function fleetTurnLoader(config,legacyServers,signal){
  const providers=fleetTurnProviders(config);
  let pending,state=providers.length||legacyServers?.length?'Ready if needed':'Off';
  async function load(){
    const rows=await Promise.all(providers.map(async address=>{
      try{
        const timeout=AbortSignal.timeout(2500);
        const response=await fetch(address,{signal:signal?AbortSignal.any([signal,timeout]):timeout,
          cache:'no-store',credentials:'omit',redirect:'error'});
        if(!response.ok)return [];
        const payload=await response.json();
        return turnList(payload?.iceServers??payload);
      }catch{return [];}
    }));
    const servers=[...turnList(legacyServers),...rows.flat()].slice(0,12);
    state=servers.length?'Credentials received':'No TURN provider returned credentials';
    return servers;
  }
  if(!config.allowRelayFallback)state='Off';
  return {
    status:()=>state,
    load:state==='Off'?undefined:()=>pending??=(load().finally(()=>{pending=null;}))
  };
}

export function bindFleetNetwork(signal){
  const dialog=document.getElementById('fleetNetworkDialog');
  const json=document.getElementById('fleetNetworkJson'),status=document.getElementById('fleetNetworkStatus');
  const recommended=document.getElementById('fleetNetworkSuggestions');
  function show(config){
    json.value=JSON.stringify(config,null,2);
    recommended.textContent=suggestions.size?'Relays shared by peers for review: '+[...suggestions].join(', '):'';
    status.textContent='';
  }
  for(const button of document.querySelectorAll('[data-fleet-network]')){
    button.addEventListener('click',()=>{show(current);dialog.showModal();},{signal});
  }
  document.getElementById('fleetNetworkDefaults').addEventListener('click',()=>show(normalizeFleetNetwork()),{signal});
  document.getElementById('fleetNetworkExport').addEventListener('click',()=>{
    try{
      const config=normalizeFleetNetwork(JSON.parse(json.value));
      const url=URL.createObjectURL(new Blob([JSON.stringify(config,null,2)+'\n'],{type:'application/json'}));
      const link=document.createElement('a');link.href=url;link.download='ocean-network.json';link.click();
      setTimeout(()=>URL.revokeObjectURL(url),1000);
    }catch(error){status.textContent=error.message;}
  },{signal});
  document.getElementById('fleetNetworkSave').addEventListener('click',()=>{
    try{
      current=normalizeFleetNetwork(JSON.parse(json.value));
      hasLocalConfig=true;
      try{localStorage.setItem(settingKey,JSON.stringify(current));}catch{}
      dialog.close();
      fleetNetworkChanges.dispatchEvent(new Event('change'));
    }catch(error){status.textContent=error.message;}
  },{signal});
}
