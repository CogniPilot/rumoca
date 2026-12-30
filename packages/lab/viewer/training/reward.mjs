// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

// Mean reward per decision. Leave penalties intact, including negative results.
export const rewardScale=.14;

// Round the total first so the seconds field cannot roll over to 60.
export function durationLabel(seconds,tenths=false){
  if(!Number.isFinite(seconds)||seconds<0)return '—';
  const scale=tenths?10:1,ticks=Math.round(seconds*scale);
  const minutes=Math.floor(ticks/(60*scale));
  const remainder=ticks%(60*scale)/scale;
  return minutes+':'+remainder.toFixed(tenths?1:0).padStart(tenths?4:2,'0');
}

// Old live hosts published the current duration with an untimed reward series.
// Only join a local recording whose final sample matches this observation.
export async function history(rows) {
  const points=rows.filter(r=>r[0]==='reward');
  const [update,seconds,,value]=rows[1];
  if(!Number(update))return [];
  if(points.length&&points[0].length>=4)return points;
  const [ ,worlds,,,,generation]=rows[0];
  try {
    const res=await fetch('./history/'+Number(generation)+'-'+Number(worlds)+'.tsv');
    if(res.ok){
      const data=(await res.text()).split('\n').slice(1,Number(update)+1).map(s=>s.split('\t'));
      if(+data.at(-1)?.[0]===+update&&+data.at(-1)?.[3]===+value){
        return data.map(([step,t,,y])=>['reward',step,y,t]);
      }
    }
  } catch { /* Historical timestamps may be unavailable. */ }
  // Never infer a time axis by multiplying one rate by the update count.
  return points.length?points:[['reward',update,value,+update===1?seconds:undefined]];
}

export function series(rows,normalized,ceiling=rewardScale){
  const points=[];
  let sum=0,seconds=0;
  for(const [name,update,value,duration] of rows){
    if(name!=='reward'||!Number.isFinite(+value)||!(+update>0))continue;
    const y=Number(value)/(normalized?ceiling:1);
    seconds+=+duration>0?Number(duration):NaN;
    sum+=y;
    if(points.length>=10)sum-=points[points.length-10].y;
    points.push({step:+update,seconds,y,mean:sum/Math.min(points.length+1,10)});
  }
  return points;
}

export function rewards(panel,ceiling=rewardScale){
  const plot=panel.querySelector('svg'),scale=panel.querySelector('select');
  const info=panel.querySelector('output'),container=panel.querySelector('.plot');
  if(!ceiling){scale.value='raw';scale.hidden=true;}
  let data=[],points=[],current=-1;
  const label=x=>x.toFixed(4);
  const metric=document.getElementById('reward');
  function select(index){
    if(index<0||index>=points.length)return;
    current=index;
    const p=points[index];
    info.textContent=durationLabel(p.seconds)+'   ·   '+label(p.y)+'   ·   Avg '+label(p.mean);
    const line=plot.querySelector('line');
    line.setAttribute('x1',p.px);line.setAttribute('x2',p.px);
  }
  function draw(){
    const normalized=scale.value==='normalized';
    points=series(data,normalized,ceiling);
    const last=points.at(-1)?.seconds;
    container.hidden=!last;
    metric.textContent=points.length?label(points.at(-1).y):'—';
    metric.parentElement.title=normalized?'Mean step reward divided by '+ceiling+'. Penalties can make it negative.':'Mean step reward before normalization.';
    if(!last)return;
    const values=points.map(p=>p.y);
    const range=normalized ? .04 : .006;
    const low=Math.min(...values),high=Math.max(...values);
    const extent=Math.max(range,high-low)*1.25;
    const min=(low+high-extent)/2;
    const y=v=>78-70*(v-min)/extent;
    const grid=[0,.5,1].map(v=>{
      const k=min+extent*v;
      return '<path d="M42 '+y(k)+'h224" stroke="#345763"/><text x="36" y="'+(y(k)+4)+'" text-anchor="end">'+k.toFixed(normalized?2:3)+'</text>';
    });
    for(const p of points)p.px=42+224*p.seconds/last;
    const path=key=>points.map(p=>p.px.toFixed(2)+','+y(p[key]).toFixed(2)).join(' ');
    plot.innerHTML=grid.join('')+
      '<text x="42" y="94">0:00</text><text x="154" y="94" text-anchor="middle">Time (m:ss)</text>'+
      '<text x="266" y="94" text-anchor="end">'+durationLabel(last)+'</text>'+
      '<polyline fill="none" stroke="#96b4d5" stroke-width="1.4" points="'+path('y')+'"/>'+
      '<polyline fill="none" stroke="#78ddca" stroke-width="2.2" points="'+path('mean')+'"/>'+
      '<line stroke="#d9f9ff" stroke-dasharray="3 3" y1="7" y2="78"/>'+
      '<circle fill="#afffee" r="3" cx="'+points.at(-1).px+'" cy="'+y(points.at(-1).y)+'"/>';
    select(points.length-1);
  }
  plot.onpointermove=event=>{
    if(!points.length)return;
    const r=plot.getBoundingClientRect();
    const x=((event.clientX-r.left)*276/r.width);
    select(points.reduce((i,p,j)=>Math.abs(x-p.px)<Math.abs(x-points[i].px)?j:i,0));
  };
  plot.onpointerleave=()=>select(points.length-1);
  plot.onkeydown=e=>{
    if(e.key==='ArrowLeft'||e.key==='ArrowRight'){
      e.preventDefault();select(current+(e.key==='ArrowLeft'?-1:1));
    }
  };
  scale.onchange=draw;
  let prior='';
  const render=async (rows,key,provided=false)=>{
    if(key!==prior){
      data=provided?rows:await history(rows);
      prior=key;
      draw();
    }
    return points;
  };
  render.select=select;
  return render;
}
