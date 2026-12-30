// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import childProcess from 'node:child_process';
import {readFileSync} from 'node:fs';
import {promisify} from 'node:util';

const mib=1024**2;
const csv='--format=csv,noheader,nounits';
const uuidPattern=/^GPU-[\da-f]{8}(?:-[\da-f]{4}){3}-[\da-f]{12}$/i;
const bytes=value=>/^\d+$/.test(value)&&Number.isSafeInteger(Number(value)*mib)?Number(value)*mib:null;
const fields=line=>line.split(',').map(field=>field.trim());

function select(rows,mask){
  if(mask===undefined)return rows.length===1?rows[0]:null;
  if(/^GPU-[\da-f][\da-f-]*$/i.test(mask)){
    const matches=rows.filter(([uuid])=>uuid.startsWith(mask));
    return matches.length===1?matches[0]:null;
  }
  if(!/^(0|[1-9]\d*)$/.test(mask))return null;
  // CUDA normally orders devices by estimated speed, independently of SMI indices.
  if(rows.length>1){
    const buses=rows.map(row=>row[5]);
    if(process.env.CUDA_DEVICE_ORDER!=='PCI_BUS_ID'||new Set(buses).size!==rows.length||
       !buses.every(bus=>/^[\dA-F]{8}:[\dA-F]{2}:[\dA-F]{2}\.\d$/.test(bus)))return null;
    rows.sort((a,b)=>a[5].localeCompare(b[5]));
  }
  return rows[Number(mask)];
}

export async function gpu(){
  try{
    const {stdout}=await promisify(childProcess.execFile)('nvidia-smi',[
      '--query-gpu=uuid,name,driver_version,memory.free,memory.total,pci.bus_id,mig.mode.current',csv,
    ],{encoding:'utf8',timeout:2000,killSignal:'SIGKILL',maxBuffer:64*1024});
    const rows=stdout.trim().split('\n').map(fields);
    if(rows.some(r=>r.length!==7||!uuidPattern.test(r[0])||!['Disabled','[N/A]'].includes(r[6])))return null;
    const device=select(rows,process.env.CUDA_VISIBLE_DEVICES);
    if(!device)return null;
    const [uuid,name,driver,free,total]=device,freeBytes=bytes(free),totalBytes=bytes(total);
    if(!name||!/^\d+(\.\d+)+$/.test(driver)||!totalBytes||freeBytes===null||freeBytes>totalBytes)return null;
    return {id:uuid+'@'+driver,name,freeBytes,totalBytes};
  }catch{return null;}
}

// A detached Linux launcher leads both a new process group and a new session.
// The comm field in /proc/<pid>/stat may itself contain spaces and parentheses.
function inGroup(pid,leader){
  try{
    const stat=readFileSync('/proc/'+pid+'/stat','utf8');
    const [,,group,session]=stat.slice(stat.lastIndexOf(')')+2).split(' ');
    return Number(group)===leader&&Number(session)===leader;
  }catch{return false;}
}

function samples(uuid,leader,totalBytes){
  let partial='',stamp='',sum=0,peak=0;
  const seen=new Set();
  function add(line){
    const [pid,used,device,time,...extra]=fields(line);
    if(device!==uuid||!/^\d+$/.test(pid)||!inGroup(pid,leader))return;
    const size=bytes(used);
    if(extra.length||size===null||!/^\d{4}\/\d\d\/\d\d \d\d:\d\d:\d\d\.\d{3}$/.test(time))
      throw Error('Invalid process memory sample');
    // SMI timestamps, unlike chunks on stdout, delimit complete query intervals.
    if(stamp!==time){stamp=time;sum=0;seen.clear();}
    if(seen.has(pid)||seen.size>=4096||sum+size>totalBytes)throw Error('Ambiguous process memory sample');
    seen.add(pid);
    sum+=size;
    peak=Math.max(peak,sum);
  }
  return {
    write(chunk){
      const rows=(partial+chunk).split('\n');
      partial=rows.pop();
      if(partial.length>1024)throw Error('Oversized process memory sample');
      for(const row of rows)add(row);
    },
    peak:()=>peak||null,
  };
}

const unavailable=async()=>null;

// The learner belongs to the caller. Only terminate our own sampling process.
export function observeMemory(child,device){
  const uuid=device?.id?.split('@')[0];
  if(process.platform!=='linux'||!uuidPattern.test(uuid)||!Number.isSafeInteger(device.totalBytes)||
    !child?.pid||child.exitCode!==null||child.signalCode!==null||!inGroup(child.pid,child.pid))return unavailable;
  const meter=samples(uuid,child.pid,device.totalBytes);
  let smi;
  try{
    smi=childProcess.spawn('nvidia-smi',[
      '--query-compute-apps=pid,used_gpu_memory,gpu_uuid,timestamp',csv,'--loop-ms=200',
    ],{stdio:['ignore','pipe','ignore']});
  }catch{return unavailable;}
  let stopped=false,failed=false,timer,resolve;
  const closed=new Promise(done=>{resolve=done;});
  function finish(_,signal){
    if(!stopped||signal!=='SIGKILL')failed=true;
    stopped=true;
    clearTimeout(timer);
    child.off('close',stop);
    process.off('exit',stop);
    resolve();
  }
  function stop(){
    if(stopped)return;
    stopped=true;
    smi.stdout.destroy();
    timer=setTimeout(()=>{smi.unref();finish();},1000);
    try{smi.kill('SIGKILL');}catch{failed=true;}
  }
  function fail(){failed=true;stop();}
  smi.once('close',finish);
  smi.on('error',fail);
  smi.stdout.on('error',fail);
  smi.stdout.setEncoding('utf8').on('data',chunk=>{
    try{meter.write(chunk);}catch{fail();}
  });
  child.once('close',stop);
  process.once('exit',stop);
  return async()=>{
    stop();
    await closed;
    return failed?null:meter.peak();
  };
}
