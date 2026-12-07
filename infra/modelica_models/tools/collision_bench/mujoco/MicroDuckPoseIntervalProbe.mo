// SPDX-License-Identifier: Apache-2.0
model MicroDuckPoseIntervalProbe "Control interval with the final body transforms used by the Ocean Web rig"
  extends MicroDuckControlIntervalProbe;
  output Real rigPosition[robotBodies,3](each unit="m");
  output Real rigRotation[robotBodies,3,3] "Body to world rotation";
protected
  Real mount[hinges,3,3];
equation
  for i in 1:hinges loop
    mount[i,:,:] = Rumoca.LieGroups.SO3.Quat.to_DCM(mountOrientation[i,:]);
  end for;
  (rigPosition, rigRotation) = Rumoca.MultiBodyLie.Math.revoluteTreePose(
    MicroDuckTreeProbe.parent, mountPosition, mount, axis,
    positionNext[8:21] - referencePosition, positionNext[1:3],
    Rumoca.LieGroups.SO3.Quat.to_DCM(positionNext[4:7]));
end MicroDuckPoseIntervalProbe;
