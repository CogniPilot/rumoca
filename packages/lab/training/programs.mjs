// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

import {resolve} from 'node:path';

// Programs a launcher built for this run, each named by a path option. One left
// out is found the way a plain checkout finds it: on PATH, in the target
// directory, or through cargo.
const flags={codegen:'codegen',scheduler:'scheduler',xtask:'xtask',carryTrainer:'carry-trainer',walkTrainer:'walk-trainer'};

export const programOptions=Object.values(flags);

// Moves the program options out of parsed command-line values into the record
// that serveLab and the training sessions read.
export function takePrograms(values){
  const programs={};
  for(const [key,flag] of Object.entries(flags)){
    if(values[flag])programs[key]=resolve(values[flag]);
    delete values[flag];
  }
  return programs;
}
