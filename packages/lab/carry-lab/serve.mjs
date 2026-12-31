// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {readFileSync,realpathSync} from 'node:fs';
import {dirname,join,resolve} from 'node:path';
import {fileURLToPath} from 'node:url';
import {parseArgs} from 'node:util';
import {serveLab} from '../training/host.mjs';
import {programOptions,takePrograms} from '../training/programs.mjs';
import {Carry} from './service.mjs';

const repo=fileURLToPath(new URL('../../../',import.meta.url));
const names=['site','physics','task','targets','fit','cublas','output','port','attach','pid','worlds','robot','sample','sizing','tasks','views'];
const {values:opts}=parseArgs({options:Object.fromEntries([...names,...programOptions].map(name=>[name,{type:'string'}]))});
const programs=takePrograms(opts);
for(const key of names.slice(0,7)){
  if(!opts[key])throw Error('Missing --'+key);
  opts[key]=key==='output'?resolve(opts[key]):realpathSync(opts[key]);
}
if(opts.attach) {
  opts.attach=realpathSync(opts.attach);
  if(!/^[1-9]\d*$/.test(opts.pid)||!/^[1-9]\d*$/.test(opts.worlds))throw Error('Attach requires --pid and --worlds');
  opts.pid=Number(opts.pid);opts.worlds=Number(opts.worlds);
}
opts.robot??='g1';
if(!['g1','agibot'].includes(opts.robot))throw Error('Unknown robot');
const {output,site}=opts;
if(opts.robot==='agibot')opts.output=join(output,'agibot');
if(opts.sample)opts.sample=realpathSync(opts.sample);
if(opts.sizing){
  opts.sizing=realpathSync(opts.sizing);
  if(!opts.sample||dirname(opts.sizing)!==realpathSync(opts.output))throw Error('Pass a sizing run for the selected robot and a sample.');
}
const tasks=opts.tasks?JSON.parse(readFileSync(opts.tasks,'utf8')):[];
if(!Array.isArray(tasks))throw Error('Expected local training task definitions');
const views=resolve(opts.views??join(output,'views'));
const carry=new Carry({...opts,repo,views,programs});
serveLab({site,output,port:Number(opts.port??48641),views,carry,tasks,programs});
