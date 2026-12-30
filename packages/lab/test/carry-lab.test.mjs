// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.


import assert from 'node:assert/strict';
import test from 'node:test';
import {mkdir,readFile,mkdtemp,rm,writeFile} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {Support,Listen} from '../viewer/generated/moving-materials.mjs';
import {decode,playback,audioFrames} from '../viewer/carry/playback.mjs';
import {history,series} from '../viewer/training/reward.mjs';
import {Carry} from '../carry-lab/service.mjs';
import {Session,best,throughput} from '../carry-lab/session.mjs';

function recording(n,frames){
  const bytes=new ArrayBuffer(16+n*frames*(217*4+1));
  const header=new DataView(bytes);
  header.setUint32(0,0x47315032);
  header.setUint32(8,n,true);
  header.setUint32(12,frames,true);
  return bytes;
}

test('pause the complete take at the last pose and never tween across a recorded reset',()=>{
  const bytes=recording(1,5);
  new Uint8Array(bytes,bytes.byteLength-5)[3]=1;
  const replay=playback(decode(bytes));
  assert.equal(replay.advance(3.7,2),4);
  assert.equal(replay.sample(0,1.5).mix,.5);
  assert.equal(replay.sample(0,2.7).mix,0);
  assert.notEqual(replay.sample(0,2.7).region,replay.sample(0,3).region);
  assert.throws(()=>decode(bytes.slice(0,-1)),/Invalid/);
  assert.equal(playback(decode(recording(2,5))).advance(4,2),1);
});

test('the viewer accepts the full four-frame pose budget for 8192 worlds',()=>{
  const data=decode(recording(8192,4));
  assert.equal(data.n,8192);
  assert.equal(data.span.length,8192*4);
  assert.throws(()=>decode(recording(8193,1)),/Invalid/);
});

function take(full){
  const next=audioFrames(full);
  let t=0;
  return (overrides={})=>next({time:t++*.02,left:0,right:0,gap:0,rotation:0,x:0,y:0,span:0,...overrides});
}

test('Modelica audio greets on each full play and whistles once after a loaded gait',async()=>{
  for(const full of [true,true,false]){
    const pose=take(full);
    assert.equal(pose().greeting,Number(full));
    assert.ok(pose({gap:.1}).lift>0);
    assert.equal(pose({gap:.8,left:.04}).greeting,0);
    assert.ok(pose({gap:.8}).left>0);
    for(let i=0;i<158;i++)assert.equal(pose({gap:.8}).whistle,0);
    pose({gap:.8,right:.06});
    assert.equal(pose({gap:.8}).whistle,full ? .82 : 0);
    pose({gap:.8,right:.06});
    assert.equal(pose({gap:.8}).whistle,0);
  }
  const source=await readFile(new URL('../viewer/carry/replay-audio.mjs',import.meta.url),'utf8');
  assert.match(source,/RumPakStd_Worlds_MovingCompany_ReplayAudio/);
});

test('spatial jumps across episodes do not sound like footsteps or carton impacts',()=>{
  const pose=take(false);
  pose({left:.08,gap:.3});
  const reset=pose({span:1,x:50});
  for(const name of ['kick','land','left','lift','drag'])assert.equal(reset[name],0);
  pose({span:1,x:50,gap:.1});
  assert.ok(pose({span:1,x:50}).land>0);
  assert.equal(pose({span:1,x:50}).land,0);
});

test('recording the same timestamp twice, rewinding or skipping over a gap resets audio',()=>{
  const sample=take(true);
  assert.equal(sample({time:0}).reset,true);
  assert.equal(sample({time:.18}).reset,false);
  for(const time of [.18,.1,.5]){
    const row=sample({time,rotation:1,x:10});
    assert.equal(row.reset,true);
    assert.equal(row.speed,0);
    assert.equal(row.servo,0);
    assert.equal(row.greeting,0);
  }
});

test('only the central lanes are audible and each rig uses its own contact support',()=>{
  const listen=(count,speaking=0)=>Listen({count,speaking,agibot:1,fullCarry:1});
  assert.deepEqual(listen(1),{center:0,west:-1,north:-1,perform:1,gain:.83,fade:.16});
  assert.deepEqual(listen(16),{center:10,west:9,north:6,perform:0,gain:.83/Math.sqrt(3),fade:.16});
  assert.equal(listen(1,1).gain,.32*.83);
  const sample={xUp:0,yUp:0,zUp:1,elevation:.072,agibot:1,carton:0};
  assert.ok(Math.abs(Support(sample).gap)<1e-12);
  assert.ok(Math.abs(Support({...sample,agibot:0,elevation:.035}).gap)<1e-12);
  assert.equal(Support({...sample,carton:1,elevation:.18169}).gap,0);
});

test('reward times use measured update durations and preserve penalties',async()=>{
  const values=Array.from({length:11},(_,i)=>['reward',i+1,i===0?-.14:.14,i===0?3:1]);
  const rows=await history([['training'],[11,1,100,.14],...values]);
  const points=series(rows,true);
  assert.equal(points[0].y,-1);
  assert.equal(points.at(-1).seconds,13);
  assert.equal(points.at(-1).mean,1);
  assert.equal(series(rows,false)[0].y,-.14);
});

test('warmup is excluded and sizing uses total transitions per measured second',()=>{
  const rate=throughput([[1,1,1e4],[2,1,100],[3,2,250]]);
  assert.equal(rate,200);
  assert.equal(best([{count:16,rate},{count:32,rate:180}]).count,16);
});

test('Lab publishes recorded sample duration and counts without starting training',async t=>{
  const dir=await mkdtemp(join(tmpdir(),'rumoca-carry-'));
  t.after(()=>rm(dir,{recursive:true,force:true}));
  await writeFile(join(dir,'poses.bin'),new Uint8Array(recording(16,3)));
  await writeFile(join(dir,'updates.tsv'),'header\n1\t3.5\t99\t0.05\t5\t7\t1\t2\n2\t0.3');
  const session=new Session({output:dir,sample:dir,robot:'agibot'});
  assert.match(session.status(),/^idle\t16\t600\t1/);
  assert.match(session.status(),/reward\t1\t0.05\t3.5\n$/);
  assert.equal(session.action('go'),false);
});

test('carry advertises the installed robot and yields training to another live task',async t=>{
  const dir=await mkdtemp(join(tmpdir(),'rumoca-carry-'));
  t.after(()=>rm(dir,{recursive:true,force:true}));
  await mkdir(join(dir,'carry'));
  for(const file of ['gui-actions.mjs','agibot-visor.mjs','carry/replay-audio.mjs'])
    await writeFile(join(dir,file),'');
  const opts={views:dir,output:dir,task:dir,repo:dir};
  const g1=new Carry({...opts,robot:'g1',attach:dir,pid:process.pid,worlds:8});
  assert.equal(g1.info().model,'RumPakStd.Entities.UnitreeG1.Plant');
  assert.equal(g1.busy(),true);
  assert.equal(g1.stop(),false);
  const a3=new Carry({...opts,robot:'agibot'});
  assert.equal(a3.info().id,'carry');
  assert.equal(a3.info().model,'RumPakStd.Entities.AgibotA3Ultra.Plant');
  assert.equal(a3.files.get('/training/robot.glb'),join(dir,'robot.glb'));
  assert.equal(a3.files.get('/training/replay-audio.mjs'),join(dir,'carry/replay-audio.mjs'));
  for(const file of ['','style.css','start.mjs','reward.mjs'])
    assert.equal(a3.files.has('/training/'+file),false);
  assert.equal(a3.busy(),false);
  const res={writeHead(code){this.code=code;},end(body){this.body=body;}};
  const api=path=>new URL('http://localhost/api/training/carry/'+path);
  a3.action=()=>assert.fail('must not launch a second trainer');
  for(const command of ['size','go','watch']){
    await a3.request({method:'POST'},res,api(command),true);
    assert.equal(res.code,409);
  }
  await a3.request({method:'GET'},res,api('status'),true);
  assert.equal(res.code,200);
  assert.equal(res.body,a3.status());
  await a3.request({method:'GET'},res,api('poses'),false);
  assert.equal(res.code,404);
});
