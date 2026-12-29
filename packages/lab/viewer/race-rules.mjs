// The host retains peer samples and the ordered call ledger across network packets.
import {
  raceCourses, RaceHeat, RaceTack, RaceClaim, RaceCall, RaceContact, RaceMark, RacePenalty, RaceTurn,
} from './generated/scene-projections.mjs';

const descriptions=Object.fromEntries(raceCourses.rules);

function tack(boat,previous,windFrom){
  const state=RaceTack({windFrom,heading:boat.heading,sheet:boat.sheet??0,
    previousOff:previous?.off??0,previousTurning:previous?.turning??0,previousSide:previous?.side??0});
  return {east:boat.east,north:boat.north,heading:boat.heading,speed:boat.speed,cat:boat.cat,
    off:state.off,turning:state.turning,side:state.side};
}

function claim(a,b,windFrom,last,other){
  return RaceClaim({windFrom,heading:a.heading,turning:+!!a.turning,
    east:a.east,north:a.north,catamaran:+!!a.cat,side:a.side??0,
    peerEast:b.east,peerNorth:b.north,peerCatamaran:+!!b.cat,peerSide:b.side??0,
    peerHeading:b.heading,peerTurning:+!!b.turning,observed:+!!(last&&other),
    lastHeading:last?.heading??0,lastEast:last?.east??0,lastNorth:last?.north??0,
    lastPeerEast:other?.east??0,lastPeerNorth:other?.north??0});
}

export function rightOfWayCall(a,b,windFrom,previousA,previousB){
  const own=claim(a,b,windFrom,previousA,previousB);
  const peer=claim(b,a,windFrom,previousB,previousA);
  const {rule}=RaceCall({ownRule:own.rule,peerRule:peer.rule,ownTurn:own.closedRoom,peerTurn:peer.closedRoom});
  return rule?String(rule):null;
}

function markSample(boat,mark,index,racing=0,priorContact=0,called=0){
  return RaceMark({east:boat.east,north:boat.north,catamaran:+!!boat.cat,
    markEast:mark.east,markNorth:mark.north,force:mark.force??0,index,racing,priorContact,called});
}

export const penaltyTurns=rule=>RacePenalty({rule:Number(rule)}).turns;

export function raceRules(){
  const encounters=new Map(),pending=[],calls=[],marked=[];
  let lastBoat,lastTime,rotation=0,distance=0,lastStage=0;
  const owed=()=>pending.reduce((sum,call)=>sum+call.turns-call.turned,0);
  function reset(){
    pending.length=calls.length=marked.length=0;encounters.clear();lastBoat=lastTime=undefined;
    distance=rotation=lastStage=0;
  }
  function update({time,stage,countdown,boat,peers,marks,windFrom}){
    if(time===lastTime)return;
    const heat=RaceHeat({stage,previousStage:lastStage,countdown,stamp:time,priorStamp:lastTime??time});
    const own=tack(boat,lastBoat,windFrom),reasons=[];
    let wellClear=true;
    for(const [id,other] of peers){
      const history=encounters.get(id)??{samples:[],touching:0};
      const peer=tack(other,history.samples.at(-1)?.peer,windFrom);
      const incident=RaceContact({racing:heat.racing,force:other.force??0,priorContact:history.touching,
        east:own.east,north:own.north,catamaran:+!!own.cat,side:own.side,off:own.off,
        peerEast:peer.east,peerNorth:peer.north,peerCatamaran:+!!peer.cat,peerSide:peer.side,peerOff:peer.off});
      wellClear&&=!!incident.clear;
      if(incident.review){
        const rounding=incident.checkRoom&&marks.some((mark,i)=>
          markSample(own,mark,i).zone&&markSample(peer,mark,i).zone);
        if(!rounding){
          const before=history.samples[0];
          const rule=rightOfWayCall(own,peer,windFrom,before?.own,before?.peer);
          if(rule)reasons.push({rule,detail:descriptions[rule]});
        }
      }
      history.touching=incident.touching;
      history.samples.push({time,own,peer});
      while(history.samples.length>1&&history.samples[1].time<heat.historyStart)history.samples.shift();
      encounters.set(id,history);
    }
    for(const id of encounters.keys())if(!peers.has(id))encounters.delete(id);
    marks.forEach((mark,i)=>{
      const result=markSample(own,mark,i,heat.racing,marked[i]??0,reasons.length);
      if(result.rule)reasons.push({rule:String(result.rule),
        detail:raceCourses.touched+(i?raceCourses.mark+i:raceCourses.pin)});
      marked[i]=result.touching;
      wellClear&&=!!result.clear;
    });
    if(heat.restart)calls.splice(0,calls.length,...pending);
    for(const reason of reasons){
      const call={...reason,turns:penaltyTurns(reason.rule),turned:0,done:false};
      pending.push(call);calls.push(call);
    }
    const call=pending[0];
    const turn=RaceTurn({interval:heat.interval,clear:+wellClear,newCall:reasons.length,
      speed:own.speed,heading:own.heading,east:own.east,north:own.north,windFrom,
      lastHeading:lastBoat?.heading??0,lastEast:lastBoat?.east??0,lastNorth:lastBoat?.north??0,
      rotation,distance,direction:call?.way??0,turned:call?.turned??0,turns:call?.turns??0});
    rotation=turn.nextRotation;
    distance=turn.nextDistance;
    if(call){
      call.turned=turn.nextTurned;
      if(turn.nextDirection)call.way=turn.nextDirection;
      if(turn.done)pending.shift().done=true;
    }
    const reason=pending[0];
    if(reason)reason.turnSide??=turn.side;
    lastBoat=own;lastTime=time;lastStage=stage;
    return {remaining:owed(),reason,turnSide:reason?.way??reason?.turnSide,
      degrees:turn.degrees,wellClear,calls};
  }
  return {update,reset};
}
