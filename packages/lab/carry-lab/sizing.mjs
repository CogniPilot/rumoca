// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {existsSync} from 'node:fs';
import {join,resolve} from 'node:path';
import {Sizing} from '../training/schedule.mjs';

export const horizon=64;
export const lengths=[100,300,600];
export const counts=[1,128,256,512,768,1024,1280,1536,1792,2048,2304,2560,3072,3584,4096,4608,4864,5120,5376,5632,6144,6656,7168,7680,8192];
const anchors=[128,512,1024,1536,2048,2560,3072,4096,4608,5120,5376,5632,6144,7168,8192];
export const probeUpdates=7;

export function carrySizing(options,selected,updates,probe){
  const {repo,output,task,robot,physics,fit,targets,cublas,reserveMiB}=options;
  const target=resolve(repo,process.env.CARGO_TARGET_DIR??'target');
  const trainer=process.env.RUMOCA_CARRY_TRAINER??join(target,'msl-fast/examples/g1_adjoint');
  const files=[trainer,physics,fit,targets,cublas,...['task.cubin','motion.f32','labels.f32','valid.u8','goal.f32']
    .map(name=>join(task,name))];
  if(process.env.RUMOCA_LAB_XTASK)files.push(process.env.RUMOCA_LAB_XTASK);
  if(selected)files.push(selected.path);
  return new Sizing({
    counts,anchors,horizon,probe,folder:join(output,'profiles'),files,reserveMiB,
    signature:existsSync(trainer)&&process.env.RUMOCA_LAB_XTASK?{robot,updates,probeUpdates,launch:'study-schedule',policy:!!selected}:null,
  });
}
