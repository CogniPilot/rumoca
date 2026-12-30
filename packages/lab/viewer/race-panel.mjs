// What the race panel shows under its clock: where the committee's start sequence stands, the legs
// of the course, the order of the boats in the heat, and the penalties called on this boat. The
// functions that decide what to show take plain values, so they run without a page; `racePanelView`
// writes their rows into the panel and touches the page only when a row has changed.

/** Seconds between two starts, and seconds before a start from which the racing rules apply. */
export const startPeriod=300,rulesFrom=240;

const clock=seconds=>Math.floor(seconds/60)+':'+String(seconds%60).padStart(2,'0');

/**
 * The steps of the start sequence with the clock reading at which each begins. `left` is the
 * seconds to the next start and `stage` this boat's race stage: 0 before its start, 1 once its
 * start is open, 2 and above on the course. One step is `now`; those before it are `done`.
 */
export function startSequence(left,stage,early=false){
  const steps=[['Warning',startPeriod],['Racing rules apply',rulesFrom],['Start',0]];
  const now=stage>=1?2:left>rulesFrom?0:1;
  const rows=steps.map(([name,at],i)=>({name,at:clock(at),state:i<now?'done':i===now?'now':'next'}));
  const note=early?'Over early: return behind the start line':
    stage>=1?'Started. Next start in '+clock(Math.max(0,Math.ceil(left))):
    now===0?'Racing rules apply in '+clock(Math.max(0,Math.ceil(left-rulesFrom))):'Start in '+clock(Math.max(0,Math.ceil(left)));
  return {rows,note};
}

// A course label such as '1p' is mark 1 left to port; 'a/b' is a gate between two marks.
function markName(label){
  if(label.includes('/'))return 'Gate '+label;
  const side=/^(.+)([ps])$/.exec(label);
  return side?'Mark '+side[1]+' to '+(side[2]==='p'?'port':'starboard'):'Mark '+label;
}

/** Names of the legs of a course from its notice labels: the start line, each mark or gate, the finish line. */
export const legNames=labels=>['Start line',...labels.map(markName),'Finish line'];

/**
 * The index in `legNames` of the leg a boat is sailing, or the number of legs once it has
 * finished. On the default course stages 2 and 3 are the two marks; on a course with a sequence,
 * stage 2 covers every mark and `legNumber` counts from 1.
 */
export function currentLeg(stage,count,legNumber){
  if(stage>=5)return count;
  if(stage===4)return count-1;
  if(stage<2)return 0;
  return Math.min(count-2,legNumber??stage-1);
}

/** The legs with what is behind, what is being sailed and what is ahead. `target` is the bearing and range to the mark being sailed for. */
export function legRows(stage,labels,legNumber,target){
  const names=legNames(labels),now=currentLeg(stage,names.length,legNumber);
  return names.map((name,i)=>({name,state:i<now?'done':i===now?'now':'next',
    detail:i===now&&target&&stage>=2?target.bearing+' · '+Math.round(target.range)+' m':''}));
}

/**
 * The boats of one heat in order: those that have finished by their time, then those on a later
 * leg, then those nearer the mark they are sailing for. A racer is `{name, heat, stage, leg, range,
 * lap, turns, self}` with `lap` in tenths of a second. The heat shown is this boat's, or the latest
 * anyone is in when this boat is in none. A boat still waiting for its start has no place and
 * comes last. Boats with no report are left out.
 */
export function positions(racers){
  const entered=racers.filter(racer=>Number.isFinite(racer.heat));
  const own=entered.find(racer=>racer.self);
  const heat=own?own.heat:Math.max(...entered.map(racer=>racer.heat));
  const far=racer=>Number.isFinite(racer.range)?racer.range:Infinity;
  return entered.filter(racer=>Math.abs(racer.heat-heat)<1).sort((a,b)=>
    (b.stage>=1)-(a.stage>=1)||(b.stage>=5)-(a.stage>=5)||(a.stage>=5?a.lap-b.lap:a.stage>=1?b.leg-a.leg||far(a)-far(b):0)||a.name.localeCompare(b.name))
    .map((racer,i)=>({...racer,place:racer.stage>=1?i+1:undefined}));
}

const whole=value=>Number.isInteger(value)&&value>=0;
/** What a boat tells the fleet about its race, as an array, or nothing when it is in no heat. */
export function packRaceLeg({heat,stage,leg,range,lap}){
  if(!(stage>=0)||!Number.isFinite(heat))return null;
  return [heat,stage,leg,Number.isFinite(range)?Math.round(range):-1,Math.round(lap)];
}
/** The report in a message from another boat, or nothing when the message is not one. */
export function readRaceLeg(message){
  if(!Array.isArray(message)||message.length!==5)return;
  const [heat,stage,leg,range,lap]=message;
  if(!Number.isFinite(heat)||!whole(stage)||stage>5||!whole(leg)||leg>64||!Number.isInteger(range)||range<-1||range>100000||
    !whole(lap)||lap>36000)return;
  return {heat,stage,leg,range:range<0?undefined:range,lap};
}

/** The penalties called on this boat in the heat: the rule, what happened, and whether its turns are owed or done. */
export function foulRows(calls,degrees=0){
  let first=true;
  return calls.map(({rule,detail,done,turns=1,turned=0})=>{
    const owed=!done&&first;
    if(!done)first=false;
    const penalty=turns===2?'Two turns (720°)':'360° turn',progress=[];
    if(!done&&turned)progress.push(turned+' of '+turns+' done');
    if(owed&&degrees)progress.push(Math.min(350,Math.floor(degrees/10)*10)+'° turned');
    return {text:'RRS '+rule+' · '+detail,state:done?'done':'owed',
      detail:[penalty+(done?' done':' owed'),...progress].join(' · ')};
  });
}

/** Write the four lists into the panel. `update` takes the rows the functions above return. */
export function racePanelView(panel){
  const part=id=>panel.querySelector('#'+id),shown=new Map();
  function list(id,rows,line){
    const section=part(id),signature=JSON.stringify(rows);
    if(shown.get(id)===signature)return;
    shown.set(id,signature);
    section.querySelector('ol,ul').replaceChildren(...rows.map(row=>{
      const item=document.createElement('li');
      if(row.state)item.dataset.state=row.state;
      if(row.state==='now'||row.self)item.setAttribute('aria-current','true');
      item.textContent=line(row);
      return item;
    }));
    const empty=section.querySelector('p[data-empty]');
    if(empty)empty.hidden=rows.length>0;
  }
  const lapClock=tenths=>Math.floor(tenths/600)+':'+((tenths%600)/10).toFixed(1).padStart(4,'0');
  return {
    update({sequence,legs,order,legLabels,fouls}){
      list('raceSequence',sequence.rows,row=>row.at+' · '+row.name);
      const note=part('raceSequence').querySelector('p');
      if(note.textContent!==sequence.note)note.textContent=sequence.note;
      list('raceLegs',legs,row=>row.name+(row.detail?' · '+row.detail:''));
      list('racePositions',order,row=>(row.place?row.place+'. ':'– ')+row.name+(row.self?' (you)':'')+' · '+
        (row.stage>=5?'Finished '+lapClock(row.lap):row.stage<1?'Before the start':(legLabels[row.leg]??'Racing')+(Number.isFinite(row.range)?' · '+Math.round(row.range)+' m':''))+
        (row.turns?' · 🚩 '+row.turns+(row.turns===1?' turn':' turns'):''));
      list('raceFouls',fouls,row=>row.text+' · '+row.detail);
    }
  };
}
