// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {readFileSync} from 'node:fs';
import {parseArgs} from 'node:util';
import {join,resolve} from 'node:path';
import {runCodegen} from '../build-weather-runtime.mjs';
import {serveLab} from './host.mjs';
import {programOptions,takePrograms} from './programs.mjs';

const options=['site','output','tasks','views','port'];
const {values}=parseArgs({options:Object.fromEntries([...options,...programOptions].map(k=>[k,{type:'string'}]))});
const programs=takePrograms(values);
for(const key of options.slice(0,2))if(!values[key])throw Error('Missing --'+key);
const tasks=values.tasks?JSON.parse(readFileSync(values.tasks,'utf8')):[];
if(!Array.isArray(tasks))throw Error('Expected local training task definitions');
values.views=resolve(values.views??join(values.output,'views'));
console.log('Discovering Modelica training tasks in the installed source packs…');
runCodegen(['--training-only','--output',values.views],undefined,programs.codegen);
serveLab({...values,tasks,programs,port:Number(values.port??48652)});
