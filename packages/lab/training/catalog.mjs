// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {readFileSync} from 'node:fs';
import {join} from 'node:path';

// A source pack may declare tasks, but only a local activation can supply
// executable paths, arguments and training resources.
const fields=new Set(['model','reference','id','kind','name','world','title','method','engine','description','steps','dt','rewardScale']);

export function catalog(views){
  const entries=JSON.parse(readFileSync(join(views,'generated/training-tasks.json'),'utf8'));
  const tasks=new Map();
  for(const entry of entries){
    if(typeof entry?.id!=='string'||!/^[a-z][a-z0-9-]{0,63}$/.test(entry.id)||Object.keys(entry).some(key=>!fields.has(key)))
      throw Error('Invalid Modelica training task metadata');
    if(tasks.has(entry.id))throw Error('Duplicate training task in Modelica catalog');
    tasks.set(entry.id,entry);
  }
  return tasks;
}

export function bindTask(entries,activation){
  const matches=[...entries.values()].filter(t=>t.kind===activation.kind);
  const id=activation.id??(matches.length===1?matches[0].id:null);
  const task=entries.get(id);
  if(!task)throw Error('Unknown Modelica training task '+(id??'· specify an id'));
  for(const [key,value] of Object.entries(task)){
    if(activation[key]!=null&&activation[key]!==value)
      throw Error('Activation conflicts with Modelica task '+task.id+' field '+key);
  }
  return {...activation,...task};
}
