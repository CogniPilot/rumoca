// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Simulation.Robotics;
function linkTransforms "Rendered link poses from world positions and rotations"
  import Quat = Rumoca.LieGroups.SO3.Quat;
  input Real p[:,3],r[size(p,1),3,3];
  output Real poses[size(p,1),7];
algorithm
  poses := zeros(size(p,1),7);
  for i in 1:size(p,1) loop
    poses[i,:] := cat(1,p[i,:],Quat.from_DCM(r[i,:,:]));
  end for;
  annotation(Inline=false);
end linkTransforms;
