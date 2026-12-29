import {BasinMotion,BasinRelease,TrialBlend,TrialShaft,TrialValue,GaugeError,WakeClock} from './gui-charts.mjs';

// Tokyo 2015 Case 3.12-000. Rotate the workshop course onto basin east.
// Workshop Y is starboard and Z is down. Basin north is port, heave is up.
export function readHeadSeaTrial(text){
  const [title,columns,zone,...lines]=text.trim().split(/\r?\n/);
  if(!title.includes('CASE3.12')||!columns.includes('Rud[deg]')||!zone.includes('EFD(IIHR)'))
    throw Error('Expected the IIHR Case 3.12 experimental record');
  const rows=[];
  for(const line of lines){
    const r=line.trim().split(/\s+/).map(Number);
    if(r.length!==15||!r.every(Number.isFinite))throw Error('Invalid experimental sample');
    if(r[0]<0)continue;
    const [stamp,x,y,z,phi,theta,psi,uBody,vBody,wBody,pBody,qBody,rBody,rudder,probe]=r;
    const {seconds:time,...values}=BasinMotion({stamp,x,y,z,phi,theta,psi,uBody,vBody,wBody,pBody,qBody,rBody,rudder,probe});
    if(rows.length&&time<=rows.at(-1).time)throw Error('Experimental clock must increase');
    rows.push({time,...values});
  }
  if(rows.length<2||rows[0].time!==0)throw Error('Missing experimental release sample');
  const a=rows[0];
  return {rows,end:rows.at(-1).time,initial:{
    ...BasinRelease(a),helm:a.helm,
    initialHeading:a.heading,initialSurge:a.surge,initialSway:a.sway,initialYawRate:a.yawRate,
    initialRoll:a.roll,initialPitch:a.pitch,initialHeave:a.heave,initialW:a.w,initialP:a.p,initialQ:a.q
  }};
}

export function sampleTrial(rows,time){
  let lo=0,hi=rows.length-1;
  while(hi-lo>1){
    const mid=(lo+hi)>>>1;
    if(rows[mid].time<=time)lo=mid;else hi=mid;
  }
  const a=rows[lo],b=rows[hi],{mix}=TrialBlend({seconds:time,first:a.time,last:b.time});
  return key=>TrialValue({a:a[key],b:b[key],mix}).value;
}

// W2025 Case 1.1-2 labels T and Q dummy. Only the two rps channels are used.
// Tokyo and Wageningen round the same nondimensional timestamps differently.
export function attachShaftRecord(trial,text){
  const [title,columns,zone,...lines]=text.trim().split(/\r?\n/);
  if(!title.includes('1.1-2_EFD')||!columns.includes('n<sub>2</sub> [rps]')||!zone.includes('EFD (mean)'))
    throw Error('Expected the W2025 Case 1.1 shaft-speed record');
  const samples=lines.map(line=>line.trim().split(/\s+/).map(Number)).filter(row=>row[0]>=0);
  if(samples.length!==trial.rows.length)throw Error('Incomplete shaft-speed record');
  for(const [i,row] of trial.rows.entries()){
    const sample=samples[i],previous=trial.rows[i-1];
    if(sample.length!==7||!sample.every(Number.isFinite))throw Error('Shaft and motion records out of sync');
    for(const [index,rpmKey,angleKey] of [[5,'portRpm','portAngle'],[6,'starboardRpm','starboardAngle']]){
      const {aligned,rpm,angle}=TrialShaft({seconds:row.time,stamp:sample[0],rps:sample[index],
        priorSeconds:previous?.time??row.time,priorRpm:previous?.[rpmKey]??0,priorAngle:previous?.[angleKey]??0});
      if(!aligned)throw Error('Shaft and motion records out of sync');
      row[rpmKey]=rpm;
      row[angleKey]=angle;
    }
  }
}

// Resample successive solver steps onto the instrument clock before comparing elevations.
export function bowGaugeComparison(rows){
  const samples=[];
  let previous,sumSquared=0;
  return {samples,append(state){
    const a=previous??state;
    while(samples.length<rows.length){
      const row=rows[samples.length];
      if(row.time>state.time)break;
      const observation=GaugeError({seconds:row.time,first:a.time,last:state.time,
        a:a.bowGauge,b:state.bowGauge,measured:row.gauge,previousSum:sumSquared,count:samples.length});
      sumSquared=observation.sumSquared;
      samples.push({time:row.time,value:observation.value,rmse:observation.rmse});
    }
    previous=state;
  }};
}

// The inbox retains adjacent physics frames for the hull, camera and free surface.
export function createWakePlayback(wakeStep){
  const frames=[];
  let clock;
  return {
    append(batch){frames.push(...batch);},
    sample(dt,end=Infinity){
      if(!frames.length)return;
      clock=WakeClock({wakeStep,elapsed:dt,stopSeconds:end,newest:frames.at(-1).state.time,
        prior:clock?.seconds??frames[0].state.time,running:clock?.playing??0});
      while(frames.length>2&&frames[1].state.time<=clock.seconds)frames.shift();
      const [left,right=left]=frames;
      const {mix}=TrialBlend({seconds:clock.seconds,first:left.state.time,last:right.state.time});
      return {left,right,mix};
    }
  };
}
