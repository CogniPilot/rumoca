// SPDX-License-Identifier: Apache-2.0
model MicroDuckRigPose "Project an integrated state at the display sampling time"
  constant Integer hinges = 14;
  constant Integer bodies = 15;
  input Real position[7+hinges] = cat(1,{0,0,0,1},zeros(3+hinges));
  input Real mountPosition[hinges,3] = zeros(hinges,3);
  input Real mountOrientation[hinges,4] = {{1,0,0,0} for i in 1:hinges};
  input Real axis[hinges,3] = {{0,0,1} for i in 1:hinges};
  input Real referencePosition[hinges] = zeros(hinges);
  output Real rigPosition[bodies,3](each unit="m");
  output Real rigRotation[bodies,3,3];
protected
  Real mount[hinges,3,3];
equation
  for i in 1:hinges loop
    mount[i,:,:] = Rumoca.LieGroups.SO3.Quat.to_DCM(mountOrientation[i,:]);
  end for;
  (rigPosition, rigRotation) = Rumoca.MultiBodyLie.Math.revoluteTreePose(
    MicroDuckTreeProbe.parent, mountPosition, mount, axis,
    position[8:7+hinges]-referencePosition, position[1:3],
    Rumoca.LieGroups.SO3.Quat.to_DCM(position[4:7]));
end MicroDuckRigPose;
