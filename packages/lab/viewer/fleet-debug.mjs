// Verbose multiplayer log, switched on by ?mpdebug=1. It follows every signaling socket and
// WebRTC connection from this page: relay verdicts, connection states, the size of each
// description and whether it carries the data channel, and the kinds of ICE candidate found.
// It records no addresses and no messages between players. What a relay itself says in a
// NOTICE, a CLOSED or a rejection, and what the browser says when it refuses a description, is
// logged up to 160 characters, with anything that looks like an address cut out.
// Lines go to the console, to a panel on the page for phones, and to
// globalThis.oceanMultiplayerLog.
const debugParameters=new URLSearchParams(globalThis.location?.search??'');
const enabled=debugParameters.get('mpdebug')==='1';
const poseTrace=enabled&&debugParameters.get('mpposetrace')==='1';
/** True when the page was opened with ?mpdebug=1. */
export const mpDebug=enabled;
const lines=[],started=globalThis.performance?.now()??0;
let panel,shown;

function show(){
  if(!panel){
    if(!globalThis.document?.body)return;
    panel=document.createElement('details');
    panel.id='multiplayerLog';panel.open=true;
    panel.style.cssText='position:fixed;left:0;bottom:0;z-index:99;max-width:min(100vw,46rem);margin:0;padding:4px 8px;'+
      'color:#dff;background:#06202bdd;font:11px/1.35 ui-monospace,monospace';
    const summary=document.createElement('summary'),copy=document.createElement('button');
    summary.textContent='Multiplayer log ';
    copy.type='button';copy.textContent='Copy';
    copy.onclick=event=>{
      event.preventDefault();
      navigator.clipboard?.writeText(lines.join('\n')).then(()=>{copy.textContent='Copied';},()=>{copy.textContent='Copy failed';});
    };
    summary.append(copy);
    shown=document.createElement('pre');
    shown.style.cssText='margin:0;max-height:34dvh;overflow:auto;white-space:pre-wrap;overflow-wrap:anywhere';
    panel.append(summary,shown);
    document.body.append(panel);
  }
  shown.textContent=lines.slice(-40).join('\n');
  shown.scrollTop=shown.scrollHeight;
}

/**
 * Text that this page did not write, made safe to log. A browser's error can quote the candidate
 * line it could not parse, and a relay's notice can name the address it saw. Candidate lines,
 * session secrets, IP addresses and local network names are replaced, and the rest is cut to 160
 * characters. Each rule takes the whole run of characters an address could be written in and asks
 * nothing of the text beside it, so a label such as 'from:' or a letter set against an address
 * does not hide it. The price is that a clock time or a word's last letters can go with it.
 */
export function mpText(text){
  const withheld='(withheld)';
  return String(text)
    .replace(/a=(?:candidate|ice-ufrag|ice-pwd|fingerprint)\b[^\r\n]*/gi,withheld)
    .replace(/candidate:[^\r\n]*/gi,withheld)
    // No lookbehind here: older Safari cannot parse it, and this module loads with the game.
    // Every pattern runs in time proportional to the text, which a relay can make 65536 long.
    .replace(/(?:\d{1,3}\.){3}\d{1,3}/g,withheld)
    // IPv6: groups of hexadecimal digits with at least two colons, starting at a group or at '::'.
    .replace(/(?:[0-9a-f]{1,4}|(?=::))(?::[0-9a-f]*){2,}/gi,withheld)
    .replace(/[0-9a-z.-]+/gi,name=>/\.local\.*$/i.test(name)?withheld:name)
    .slice(0,160);
}

/** Add a line to the multiplayer log. Does nothing unless the page was opened with ?mpdebug=1. */
export function mpLog(...parts){
  if(!enabled)return;
  const line='[mp +'+((performance.now()-started)/1000).toFixed(1)+'s] '+parts.join(' ');
  lines.push(line);
  if(lines.length>4000)lines.shift();
  console.log(line);
  show();
}

// Keep packet-rate logging out of the on-screen signaling panel.
export function mpPoseLog(event,peer,record,now){
  if(!poseTrace||!record)return;
  const {model,generation,sequence,sampledAt}=record;
  console.debug('[mp pose]',event,peer?.slice(0,6),model,generation,sequence,
    'sample',sampledAt.toFixed(1),'local',(now??performance.now()).toFixed(1));
}

const count=(tally,key)=>{tally[key]=(tally[key]??0)+1;};
const tallyText=tally=>Object.entries(tally).map(([key,n])=>key+'×'+n).join(' ')||'none';
function describe(description){
  const sdp=description?.sdp??'',kinds={};
  for(const [,kind] of sdp.matchAll(/^a=candidate:.* typ (\w+)/gm))count(kinds,kind);
  return (description?.type??'?')+' · '+sdp.length+' bytes · '+(/^m=application/m.test(sdp)?'data channel':'NO DATA CHANNEL')+
    ' · candidates '+tallyText(kinds);
}

function traceSockets(){
  const Native=globalThis.WebSocket;
  globalThis.WebSocket=class extends Native{
    constructor(url,protocols){
      super(url,protocols);
      let host='socket';
      try{host=new URL(url,location.href).host;}catch{}
      const seen={accepted:0,rejected:0,events:0,sent:0};
      this.mpSeen=seen;
      mpLog('relay',host,'connecting');
      this.addEventListener('open',()=>mpLog('relay',host,'open'));
      this.addEventListener('error',()=>mpLog('relay',host,'ERROR'));
      this.addEventListener('close',event=>mpLog('relay',host,'closed · code',event.code,'· sent',seen.sent,
        '· accepted',seen.accepted,'· rejected',seen.rejected,'· events received',seen.events));
      this.addEventListener('message',({data})=>{
        if(typeof data!=='string'||data.length>65536||data[0]!=='[')return;
        let message;
        try{message=JSON.parse(data);}catch{return;}
        const [kind,,verdict,reason]=message;
        if(kind==='EVENT')seen.events++;
        else if(kind==='OK'&&verdict===true){if(!seen.accepted++)mpLog('relay',host,'accepted the first event');}
        else if(kind==='OK'){seen.rejected++;mpLog('relay',host,'REJECTED an event:',mpText(reason));}
        else if(kind==='NOTICE'||kind==='CLOSED')mpLog('relay',host,kind+':',mpText(message.slice(1).join(' ')));
      });
    }
    send(data){this.mpSeen.sent++;return super.send(data);}
  };
}

function traceConnections(){
  const Native=globalThis.RTCPeerConnection;
  let made=0,prepared=0,announce;
  globalThis.RTCPeerConnection=class extends Native{
    constructor(config){
      super(config);
      const name='pc'+ ++made,held=[],found={};
      let live=false;
      // Offers are prepared in a pool. A connection is reported in full once a peer uses it.
      const say=(...parts)=>{if(live)mpLog(name,...parts);else held.push(parts);};
      const wake=()=>{
        if(live)return;
        live=true;
        for(const parts of held.splice(0))mpLog(name,...parts);
      };
      this.mpSay=say;this.mpWake=wake;
      const servers=(config?.iceServers??[]).flatMap(server=>[].concat(server.urls??[]));
      say('created ·',servers.filter(url=>/^stun:/i.test(url)).length,'STUN ·',servers.filter(url=>/^turns?:/i.test(url)).length,
        'TURN'+(config?.iceTransportPolicy==='relay'?' · relay only':''));
      prepared++;
      clearTimeout(announce);
      announce=setTimeout(()=>mpLog(prepared,'connections prepared so far'),1000);
      this.addEventListener('signalingstatechange',()=>say('signaling',this.signalingState));
      this.addEventListener('icegatheringstatechange',()=>{
        if(this.iceGatheringState==='complete')say('gathered candidates',tallyText(found));
      });
      this.addEventListener('icecandidate',({candidate})=>{if(candidate)count(found,(candidate.type||'other')+'/'+(candidate.protocol||'?'));});
      this.addEventListener('icecandidateerror',event=>{
        let host='';
        try{host=new URL(event.url.replace(/^(stun|turns?):/,'https://')).host;}catch{}
        say('ICE server error',event.errorCode,host);
      });
      this.addEventListener('iceconnectionstatechange',()=>{wake();say('ICE',this.iceConnectionState);});
      this.addEventListener('connectionstatechange',async()=>{
        wake();
        if(this.connectionState!=='connected'){say('connection',this.connectionState==='failed'?'FAILED':this.connectionState);return;}
        let route='';
        try{
          const stats=await this.getStats(),rows=[...stats.values()];
          const pair=stats.get(rows.find(row=>row.type==='transport')?.selectedCandidatePairId)??
            rows.find(row=>row.type==='candidate-pair'&&row.nominated&&row.state==='succeeded');
          const near=stats.get(pair?.localCandidateId),far=stats.get(pair?.remoteCandidateId);
          // A relayed route also names how this browser reaches its TURN server (udp, tcp or tls), which is what
          // a restricted network allows or blocks.
          if(near&&far)route=' via '+near.candidateType+' ↔ '+far.candidateType+' ('+near.protocol+
            (near.candidateType==='relay'&&near.relayProtocol?' · TURN over '+near.relayProtocol:'')+')'+
            (Number.isFinite(pair.currentRoundTripTime)?' · '+Math.round(pair.currentRoundTripTime*1000)+' ms':'');
        }catch{}
        say('connected'+route);
      });
      this.addEventListener('datachannel',()=>say('data channel received'));
    }
    async setLocalDescription(description){
      const result=await super.setLocalDescription(description);
      this.mpSay('local',description?.type==='rollback'?'rollback':describe(this.localDescription));
      return result;
    }
    async setRemoteDescription(description){
      this.mpWake();
      try{
        const result=await super.setRemoteDescription(description);
        this.mpSay('remote',describe(description));
        return result;
      }catch(error){
        this.mpSay('remote',describe(description),'REFUSED:',mpText(error));
        throw error;
      }
    }
    async addIceCandidate(candidate){
      this.mpSay('remote candidate',/ typ (\w+)/.exec(candidate?.candidate??'')?.[1]??'end');
      return super.addIceCandidate(candidate);
    }
    close(){this.mpSay('closed');return super.close();}
  };
}

if(enabled){
  globalThis.oceanMultiplayerLog=lines;
  mpLog('multiplayer log on ·',navigator.userAgent);
  mpLog('online',navigator.onLine,'· secure context',isSecureContext,'· connection',navigator.connection?.effectiveType??'unknown');
  if(typeof WebSocket==='function')traceSockets();
  if(typeof RTCPeerConnection==='function')traceConnections();
  else mpLog('This browser has no RTCPeerConnection. WebRTC is unavailable.');
  addEventListener('online',()=>mpLog('network came online'));
  addEventListener('offline',()=>mpLog('network went OFFLINE'));
}
