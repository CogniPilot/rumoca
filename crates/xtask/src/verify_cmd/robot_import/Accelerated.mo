// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

model Accelerated
  extends MassLoop.Example(system(effort={0,0,0,0,0,0,0.0308}));
  output Real gap=sqrt(sum(system.closureError .^ 2));
  output Real speedError=system.velocity[7]-time;
  output Real angleError=system.position[8]-time*time/2;
equation
  assert(gap<1e-10,"closure separated");
  assert(abs(speedError)<1e-7,"wrong acceleration");
  assert(abs(angleError)<1e-7,"wrong angle");
end Accelerated;
