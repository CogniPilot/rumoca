import test from 'node:test';
import assert from 'node:assert/strict';
import {matchPlayback,matchPresentation} from '../viewer/match-presentation.mjs';

function snapshot(tick) {
  const pilot = () => ({health:100,rack:63,flash:0,defense:{chaff:3,flares:4}});
  return {elapsed:tick*.04,winner:null,pilots:[pilot(),pilot()]};
}

test('fast match coalesces repeated poses and normal 25 Hz playback shows each one', () => {
  const present = matchPresentation();
  const count = Array.from({length:500},(_,i)=>present(i*2,snapshot(i),0)).filter(Boolean).length;
  assert.ok(count >= 115 && count <= 120);
  for(let i=0;i<25;i++)assert.equal(present(1000+i*40,snapshot(i),0),true);
});

test('present one-tick cues, new subjects, the result and the reset immediately', () => {
  for(const change of [
    a=>a.pilots[1].flash=.04,
    a=>a.pilots[1].rack=31,
    a=>a.pilots[1].defense.chaff--,
    a=>a.pilots[0].defense.flares--,
    a=>a.pilots[0].health=0,
    a=>a.winner=2,
    a=>a.winner=0,
    a=>a.pilots.pop(),
  ]) {
    const present=matchPresentation();
    present(10,snapshot(0),0);
    assert.equal(present(11,snapshot(1),0),false);
    const active=snapshot(2);
    change(active);
    assert.equal(present(12,active,0),true);
    assert.equal(present(13,snapshot(3),0),true);
    assert.equal(present(14,snapshot(4),1),true);
    assert.equal(present(15,snapshot(5),1,true),true);
    assert.equal(present(16,snapshot(0),1),true);
  }
});

test('flash edges and forced notices publish immediately without shifting the next deadline', () => {
  const present = matchPresentation();
  const shot = (i, flash, force) => {
    const arena = snapshot(i);
    arena.pilots[0].flash = flash;
    return present(10+i,arena,0,force,1);
  };
  assert(shot(0,0));
  assert(shot(1,.08));
  assert(!shot(2,.04));
  assert(shot(3,0));
  assert(shot(4,0,'launchWait'));
  assert(!shot(8,0));
  assert(shot(9,0));
});

test('on-time 120 Hz and slower pilots retain every early tick', () => {
  for(const budget of [1000/120,1000/60,40]){
    const present=matchPresentation();
    for(let i=0;i<120;i++){
      const jitter=i%2?-1.5:1;
      assert.ok(present(i*budget+jitter,snapshot(i),0,false,budget));
    }
  }
});

test('faster playback keeps the display deadline independent of packet phase', () => {
  const present=matchPresentation();
  const frames=Array.from({length:1200},(_,i)=>present(i*4.2,snapshot(i),0,false,4.2));
  assert.ok(Math.abs(frames.filter(Boolean).length-1200*4.2*120/1000)<2);
});

test('one presentation instant drives all poses, mounted equipment, tracks and displays', () => {
  const lifetime=new AbortController();
  let disposed=0;
  const lerp=(a,b,t)=>[a[0]+t*(b[0]-a[0])];
  const playback=matchPlayback({
    samplePoses:lerp,
    FlightReadouts:class {sample=lerp;free(){disposed++;}},
  },lifetime.signal);
  playback.bind(['airspeed']);
  const frame=n=>({
    arena:{...snapshot(n),events:[],shots:[{id:1,position:[n,2*n,3*n]}]},
    time:.04*n,focus:0,budgetMs:40,instruments:[80+n],
    fleet:[{poses:[n],carried:[n+50]},{poses:[n+100]}],
  });
  const a=frame(1), b=frame(2);
  const sample=playback.prepare(a,b)(.25);
  assert.equal(sample.presentationTime,.05);
  assert.equal(sample.arena.elapsed,.05);
  assert.deepEqual(sample.poses,[1.25]);
  assert.deepEqual(sample.fleet[0].carried,[51.25]);
  assert.deepEqual(sample.fleet[1].poses,[101.25]);
  assert.deepEqual(sample.arena.shots[0].position,[1.25,2.5,3.75]);
  assert.deepEqual(sample.instruments,[81.25]);
  assert.deepEqual(a,frame(1));
  assert.deepEqual(b,frame(2));
  for(const change of [
    x=>x.focus=1,x=>x.time=.12,x=>x.time=a.time,x=>x.budgetMs=1000/120,
    x=>x.arena.events.push({id:0}),x=>x.arena.pilots[1].rack--,
    x=>x.arena.pilots[0].defense.chaff--,x=>x.arena.pilots[1].flash=.02,
    x=>x.arena.elapsed=a.arena.elapsed,x=>x.arena.pilots.pop(),
    x=>x.arena.pilots[0].health=0,x=>x.arena.winner=2,
  ]){
    const next=frame(2);
    change(next);
    assert.equal(playback.prepare(a,next),undefined);
  }
  const spawned=frame(2);
  spawned.arena.shots.unshift({id:17,position:[100,10,50]});
  const tracks=playback.prepare(a,spawned)(.5).arena.shots;
  assert.deepEqual(tracks[0],spawned.arena.shots[0]);
  assert.deepEqual(tracks[1].position,[1.5,3,4.5]);
  const fast=n=>({...frame(n),time:n/60,budgetMs:1000/60});
  assert.equal(playback.prepare(fast(1),fast(2))(.5).presentationTime,1/40);
  lifetime.abort();
  assert.equal(disposed,1);
});
