function cruiserHeading(data){
  const [x,y,z,w]=data.subarray(220,224);
  return Math.atan2(2*(w*z+x*y),1-2*(y*y+z*z));
}

export class ReceiveDeadline {
  constructor(periodMs){
    this.periodMs=periodMs;
    this.receiveGraceMs=periodMs/2;
    this.arrivalIntervals=[];
    this.missedArrivalSlots=0;
    this.receiveGaps=[];
  }

  receive(now){
    if(this.lastArrival!==undefined){
      const interval=now-this.lastArrival;
      this.arrivalIntervals.push(interval);
      if(this.arrivalIntervals.length>32)this.arrivalIntervals.shift();
      const missed=this.missedSlots(interval);
      if(missed){
        this.missedArrivalSlots+=missed;
        this.receiveGaps.push({startMs:this.lastArrival,endMs:now,gapMs:interval,missedSlots:missed});
        if(this.receiveGaps.length>16)this.receiveGaps.shift();
      }
    }
    this.lastArrival=now;
  }

  missedSlots(gapMs){
    return this.periodMs?Math.max(0,Math.floor((gapMs-this.receiveGraceMs)/this.periodMs)):0;
  }

  overdue(now){return this.missedSlots(now-(this.lastArrival??now));}

  diagnostics(now){
    const intervals=[...this.arrivalIntervals].sort((a,b)=>a-b);
    const pendingSlots=this.overdue(now);
    return {lastPacketMs:Math.max(0,now-this.lastArrival),periodMs:this.periodMs,receiveGraceMs:this.receiveGraceMs,
      pendingSlots,missedSlots:this.missedArrivalSlots+pendingSlots,recentGaps:this.receiveGaps.slice(),
      p95IntervalMs:intervals[Math.ceil(.95*intervals.length)-1],worstIntervalMs:intervals.at(-1)};
  }
}

// Sender times and local arrival times are monotonic milliseconds with unrelated origins.
export class PeerTimeline {
  constructor(timestampIndex = 215, periodMs = 0, minimumDelay = 100) {
    this.timestampIndex = timestampIndex;
    this.samples = [];
    this.clockOffset = Infinity;
    this.presentationOffset = Infinity;
    this.minimumDelay = minimumDelay;
    this.presentationDelay = Math.max(150, minimumDelay);
    this.presentationTime = this.presentedAt = undefined;
    this.receiveDeadline=periodMs?new ReceiveDeadline(periodMs):undefined;
    this.reordered=0;
    this.frames=this.heldFrames=this.predictedFrames=0;
  }

  receive(data, arrival) {
    // Earlier clients leave this reserved float at zero.
    const stamp = data[this.timestampIndex];
    return this.receiveAt(data, stamp > 0 ? stamp * 1000 : arrival, arrival);
  }

  receiveAt(data, sent, arrival) {
    const latest = this.samples.at(-1);
    if(latest&&sent<=latest.sent){this.reordered++;return false;}
    this.receiveDeadline?.receive(arrival);
    if (latest && arrival - latest.arrival > 2500) {
      this.samples.length = 0;
      this.clockOffset = Infinity;
      this.presentationTime = this.presentedAt = undefined;
    }
    // The smallest observed transit delay maps sender time onto the local clock.
    this.clockOffset = Math.min(this.clockOffset, arrival - sent);
    this.samples.push({sent, arrival, data});
    if (this.samples.length > 8) this.samples.shift();
    this.presentationOffset=Math.min(...this.samples.map(sample=>sample.arrival-sample.sent));
    const intervals=[];
    for(let i=1;i<this.samples.length;i++){
      const next=this.samples[i],prior=this.samples[i-1];
      if(next.sent-prior.sent<=250)
        intervals.push(next.arrival-prior.sent-this.presentationOffset);
    }
    intervals.sort((a,b)=>a-b);
    this.presentationDelay=intervals.length<2?Math.max(150,this.minimumDelay):
      Math.max(this.minimumDelay,Math.min(195,intervals[Math.ceil(.67*intervals.length)-1]+12));
    return true;
  }

  writeTraffic(now, rows, offset, cruiser=false) {
    if (!this.latest || this.age(now) > 650) return false;
    const {data,sent}=this.latest;
    const x=cruiser?data[217]:data[0],y=cruiser?data[218]:data[1];
    const yaw=cruiser?cruiserHeading(data):data[2];
    // Fresh coincident boats still reach the contact solver, which uses
    // fleet ranks to separate exactly overlapping Hobie hulls.
    let ve=data[212],vn=data[213],yawRate=data[214];
    if(cruiser){
      ve=vn=yawRate=0;
      const previous=this.samples.at(-2),dt=previous?(sent-previous.sent)*.001:0;
      if(dt>.005&&dt<.5){
        ve=(x-previous.data[217])/dt;vn=(y-previous.data[218])/dt;
        const turn=yaw-cruiserHeading(previous.data);
        yawRate=Math.atan2(Math.sin(turn),Math.cos(turn))/dt;
      }
    }
    rows.set([1,x,y,yaw,ve,vn,yawRate,cruiser?data[219]:data[3],cruiser?2:data[207]],offset);
    return true;
  }

  at(now) {
    return this.sampleAt(now-this.clockOffset-150);
  }

  sampleAt(target) {
    let left = this.samples[0];
    for (const right of this.samples) {
      if (right.sent >= target) {
        const span = right.sent - left.sent;
        return {left: left.data, right: right.data, fraction: span ? (target - left.sent) / span : 0};
      }
      left = right;
    }
    return {left: left.data, right: left.data, fraction: 0};
  }

  // Presentation can bridge a brief gap. Physics still consumes measured
  // snapshots and uses its existing freshness checks.
  presentationAt(now){
    const latest=this.latest,previous=this.samples.at(-2);
    const span=previous?latest.sent-previous.sent:0;
    const prediction=span>=30&&span<=250?Math.min(125,span):0;
    const ideal=now-this.presentationOffset-this.presentationDelay;
    const elapsed=Math.max(0,now-(this.presentedAt??now)),time=this.presentationTime;
    const target=time===undefined?ideal:
      Math.max(time+.6*elapsed,Math.min(ideal,time+(ideal-time>200?1.65:1.2)*elapsed));
    this.presentedAt=now;
    this.presentationTime=Math.min(target,latest.sent+prediction);
    this.frames++;
    if(elapsed>0&&this.presentationTime===time)this.heldFrames++;
    if(this.presentationTime>latest.sent){
      this.predictedFrames++;
      return {left:previous.data,right:latest.data,fraction:1+(this.presentationTime-latest.sent)/span};
    }
    return this.sampleAt(this.presentationTime);
  }

  diagnostics(now){
    return {...this.receiveDeadline?.diagnostics(now),bufferMs:this.presentationDelay,
      reordered:this.reordered,frames:this.frames,heldFrames:this.heldFrames,predictedFrames:this.predictedFrames};
  }

  // Use the same pair that was rendered, or the nearest measured interval
  // while holding its endpoint. Legacy packets have only arrival timestamps.
  motionSpan(left,right){
    const index=this.samples.findIndex(sample=>sample.data===right);
    const end=left===right&&index===0?1:index;
    const prev=this.samples[end-1],next=this.samples[end];
    if(!prev||!next)return;
    const dt=(next.sent-prev.sent)*.001;
    if(dt>.005&&dt<=2.5)return {from:prev.data,to:next.data,dt};
  }

  age(now) { return now - (this.latest.sent + this.clockOffset); }

  get latest() { return this.samples.at(-1); }
}
