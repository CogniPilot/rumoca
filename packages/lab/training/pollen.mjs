// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

// Read the flat walking task written by microduck_training/rollout.py.
// The writer flushes each NumPy array before appending its JSONL index row.
import {closeSync,existsSync,fstatSync,openSync,readFileSync,readSync} from 'node:fs';
import {endianness} from 'node:os';
import {join} from 'node:path';

const task='Mjlab-Velocity-Flat-MicroDuck';
const steps=24,dt=.02;
const columns=['qpos','qvel','policy_action','reward','done'];
const rowWords=22+21+15+2,poseWords=22,bigEndian=endianness()==='BE';

// Microduck.glb has BamWalker.home baked into its sibling transforms.
// world.mjs subtracts these angles when applying the recorded joint positions.
const rest=[0,0,.12,1,0,0,0, 0,-.0872665,-.457924,-.00494,.452984,
  .349066,.349066,0,0, 0,.0872665,.457924,.00494,-.452984];

function budget(root,run,fallback){
  if(run.iterations_override!=null)return run.iterations_override;
  // An unmodified full run declares its budget in the agent parameters.
  const params=join(root,task,'params','agent.yaml');
  if(!existsSync(params))return fallback;
  const found=/^max_iterations:\s*(\d+)\s*$/m.exec(readFileSync(params,'utf8'));
  return found?Number(found[1]):fallback;
}

function readGrid(root,file,worlds,fallback,trainingWorlds){
  const layout=JSON.parse(readFileSync(file,'utf8'));
  const manifest=join(root,'manifest.json');
  const run=existsSync(manifest)?JSON.parse(readFileSync(manifest,'utf8')):{};
  // Older recordings only identify the full scene size in the run manifest.
  const count=layout.environments??run.environments;
  const updates=budget(root,run,fallback);
  if(!Number.isSafeInteger(count)||count<worlds||
    (trainingWorlds!==undefined?
      (layout.backend!=='rumoca-cuda'||count!==trainingWorlds):
      (layout.environments!==undefined&&count!==worlds))||
    (run.environments!==undefined&&run.environments!==count)||
    !Number.isSafeInteger(updates)||updates<1||
    !Array.isArray(layout.worlds)||layout.worlds.length!==worlds||layout.worlds.some((v,i)=>v!==i)||
    layout.seconds_per_frame!==dt||layout.positions!==22||layout.velocities!==21||
    layout.action_width!==15||JSON.stringify(layout.columns)!==JSON.stringify(columns))
    throw Error('Unexpected Pollen walking layout');
  // MJLab TerrainEntity._compute_env_origins_grid with 2 m flat terrain spacing.
  // Preserve the randomized spawn offset and movement within the world.
  const rows=Math.ceil(count/Math.floor(Math.sqrt(count))),cols=Math.ceil(count/rows);
  return {
    count,updates,
    x:layout.worlds.map(i=>rows-1-2*Math.floor(i/cols)),
    y:layout.worlds.map(i=>2*(i%cols)-(cols-1)),
  };
}

function opened(file,fn){
  const fd=openSync(file,'r');
  try{return fn(fd);}
  finally{closeSync(fd);}
}

function fill(fd,bytes,start,length=bytes.length){
  for(let n=0;n<length;){
    const read=readSync(fd,bytes,n,length-n,start+n);
    if(!read)throw Error('Truncated Pollen recording');
    n+=read;
  }
  return bytes;
}

// np.save emits independent v1.0 arrays. Require the pinned C-order f32
// representation and exact shape before using any payload offsets.
function payload(fd,start,worlds){
  const magic=fill(fd,Buffer.allocUnsafe(10),start);
  const n=magic.readUInt16LE(8);
  if(magic.toString('latin1',0,8)!=='\x93NUMPY\x01\x00'||n>1024)
    throw Error('Invalid Pollen NumPy header');
  const header=fill(fd,Buffer.allocUnsafe(n),start+10).toString('latin1');
  const match=/^\{'descr': '<f4', 'fortran_order': False, 'shape': \((\d+), (\d+), (\d+)\), \} *\n$/.exec(header);
  if(!match||Number(match[1])!==steps||Number(match[2])!==worlds||Number(match[3])!==rowWords)
    throw Error('Invalid Pollen NumPy type or shape');
  return start+10+n;
}

// Bound scratch space even when importing a complete training run.
function visit(fd,start,worlds,fn){
  const rows=steps*worlds;
  const batch=Math.min(rows,2048);
  const data=new Float32Array(batch*rowWords),bytes=Buffer.from(data.buffer);
  for(let i=0;i<rows;i+=batch){
    const size=Math.min(rows-i,batch)*rowWords;
    fill(fd,bytes,start+4*i*rowWords,4*size);
    if(bigEndian)bytes.swap32();
    for(let j=0;j<size;j+=rowWords){
      const done=data[j+rowWords-1];
      if(done!==0&&done!==1)throw Error('Invalid Pollen reset marker');
      fn(data,j,i+j/rowWords,done);
    }
  }
}

function summary(fd,entry,worlds,prior){
  let sum=0,ends=prior;
  visit(fd,entry.start,worlds,(data,offset,i,done)=>{
    sum+=data[offset+rowWords-2];
    ends+=done;
  });
  if(!Number.isFinite(sum))throw Error('Invalid Pollen reward');
  return [entry.elapsed,sum/(steps*worlds),ends];
}

export function writePollenPose(out,dst,data,offset,x,y){
  // xyz, wxyz, left leg, neck pitch, head pitch/yaw/roll and right leg.
  // jaw_soft on this rig is head roll. Skip only Pollen's independent mouth.
  for(let k=0;k<21;k++){
    const value=data[offset+(k<16?k:k+1)];
    if(!Number.isFinite(value))throw Error('Invalid Pollen pose');
    out[dst+k]=value;
  }
  out[dst]-=x;
  out[dst+1]-=y;
}

function poses(fd,entry,grid,worlds){
  const out=new Float32Array(steps*worlds*poseWords),age=new Int32Array(out.buffer);
  visit(fd,entry.start,worlds,(data,offset,i,done)=>{
    const dst=i*poseWords,lane=i%worlds;
    writePollenPose(out,dst,data,offset,grid.x[lane],grid.y[lane]);
    // MJLab auto-resets before returning the step's qpos.
    age[dst+21]=1-done;
  });
  const packet=Buffer.from(out.buffer);
  return bigEndian?packet.swap32():packet;
}

export function pollenRecording(runDir,worlds,updates,trainingWorlds){
  if(!Number.isSafeInteger(worlds)||worlds<1||!Number.isSafeInteger(updates)||updates<1)
    throw Error('Invalid Pollen run dimensions');
  const dir=trainingWorlds===undefined?join(runDir??'',task,'rollout'):join(runDir,'rollouts');
  const layout=join(dir,'layout.json'),index=join(dir,'index.jsonl'),frames=join(dir,'frames.npy');
  const entries=[],payloadBytes=4*steps*worlds*rowWords;
  let grid,cursor=0,end=0;

  function scan(fd){
    const length=fstatSync(fd).size-cursor;
    if(length<0)throw Error('Truncated Pollen index');
    if(!length)return;
    const text=fill(fd,Buffer.allocUnsafe(length),cursor).toString('latin1');
    opened(frames,source=>{
      const size=fstatSync(source).size;
      let first=0;
      for(let last=text.indexOf('\n');last>=0;last=text.indexOf('\n',first)){
        const row=JSON.parse(text.slice(first,last));
        const elapsed=row.training_elapsed_seconds;
        if(row.iteration!==entries.length||entries.length>=grid.updates||row.frames!==steps||
          row.offset!==end||!Number.isFinite(elapsed)||elapsed<=(entries.at(-1)?.elapsed??0)||
          (row.total_steps!==undefined&&row.total_steps!==(row.iteration+1)*steps*grid.count))
          throw Error('Inconsistent Pollen update');
        const start=payload(source,end,worlds);
        const next=start+payloadBytes;
        if(next>size)throw Error('Truncated Pollen frames');
        entries.push({start,elapsed});
        end=next;
        cursor+=last+1-first;
        first=last+1;
      }
    });
  }

  function refresh(){
    if(!runDir||(!grid&&!existsSync(layout)))return;
    grid??=readGrid(runDir,layout,worlds,updates,trainingWorlds);
    opened(index,scan);
  }

  return {
    steps,dt,q0:[...rest],bytes:payloadBytes+512,
    read(history){
      refresh();
      if(history.length>entries.length)throw Error('Missing Pollen updates');
      if(history.length<entries.length)opened(frames,fd=>{
        while(history.length<entries.length){
          history.push(summary(fd,entries[history.length],worlds,history.at(-1)?.[2]??0));
        }
      });
      return grid?.updates??0;
    },
    window(i){
      if(!Number.isSafeInteger(i)||i<0)throw RangeError('Invalid Pollen window');
      if(i>=entries.length)refresh();
      if(i>=entries.length)throw RangeError('Unpublished Pollen window');
      return opened(frames,fd=>poses(fd,entries[i],grid,worlds));
    },
  };
}
