import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {closeSync, openSync, readFileSync} from 'node:fs';
import {join} from 'node:path';
import {createInterface} from 'node:readline';
import {stripVTControlCharacters} from 'node:util';

export function checkPose(values) {
  assert.equal(values?.length, 7, 'Missing rendered pose');
  assert(values.every(Number.isFinite), 'Nonfinite pose');
  assert(Math.abs(Math.hypot(...values.slice(3))-1) < .002, 'Invalid orientation');
}

const poseFields = ['r[1]', 'r[2]', 'r[3]', 'q[1]', 'q[2]', 'q[3]', 'q[4]']
  .map(field => 'system.rendered.pose.' + field);

function protocol(child) {
  const lines = createInterface({input:child.stdout})[Symbol.asyncIterator]();

  return async function request(event, message) {
    if (message) child.stdin.write(JSON.stringify(message) + '\n');
    const {value} = await lines.next();
    if (value === undefined) throw Error('Session closed before ' + event);
    const reply = JSON.parse(value);
    if (reply.event === 'error') throw Error(reply.message);
    assert.equal(reply.event,event);
    return reply;
  };
}

async function sample(request, {outputs = poseFields, inputs = []}) {
  async function snapshot(time) {
    const reply = await request('values',{command:'values', names:outputs});
    assert.equal(reply.time,time);
    assert.equal(reply.values.length,outputs.length);
    for (const [i,value] of reply.values.entries())
      assert(Number.isFinite(value), 'Missing or nonfinite ' + outputs[i]);
    checkPose(reply.values.slice(0,7));
    return reply.values;
  }

  const hello = await request('hello');
  assert.equal(hello.protocol_version,1);
  const initial = await snapshot(0);
  if (inputs.length) await request('ok',{command:'set_inputs', inputs});
  const {time} = await request('ok',{command:'step',dt:0.02});
  assert(Math.abs(time-0.02) < 1e-8, 'Clock did not advance');
  const final = await snapshot(time);
  await request('closed',{command:'close'});
  return {initial,time,final};
}

function diagnostics(log) {
  const lines = stripVTControlCharacters(readFileSync(log,'utf8')).split('\n');
  const start = lines.findIndex(line => /error|panicked|\bE[A-Z]\d{3}\b/i.test(line));
  return start < 0 ? [] : lines.slice(start,start+5);
}

export async function withSession(compiler,args,directory,run) {
  const log = join(directory,'stderr');
  const fd = openSync(log,'w');
  const child = spawn(compiler,args,{stdio:['pipe','pipe',fd],timeout:900000});
  closeSync(fd);
  const failed = new Promise((_, reject) => {
    child.once('error',reject);
    child.stdin.on('error',reject);
  });
  const closed = new Promise(resolve => child.once('close',(code,signal) => resolve(signal ?? code)));
  try {
    const result = await Promise.race([run(protocol(child)),failed]);
    assert.equal(await closed,0);
    return result;
  } catch (error) {
    child.kill();
    const result = await closed;
    const reason = result === 'SIGTERM' ? 'Stopped before completion' : 'exit ' + result;
    throw Error([error.message + ' (' + reason + ')', ...diagnostics(log)].join('\n'), {cause:error});
  }
}

export async function probe(compiler,args,directory,position,selection = {}) {
  const pose = await withSession(compiler,args,directory,request => sample(request,selection));
  for (const axis of [0,1]) {
    assert(Math.abs(pose.initial[axis]-position[axis]) < .01,
      'Wrong spawn position ' + JSON.stringify(pose.initial));
  }
  return pose;
}
