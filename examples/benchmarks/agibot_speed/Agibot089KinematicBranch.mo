// SPDX-License-Identifier: Apache-2.0
model Agibot089KinematicBranch "One root-to-leaf chain from the SONIC 089 branch schedule"
  import Frames = Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;

  input Real q[68] = zeros(68);
  input Real qReference[68] = zeros(68);
  input Integer firstJoint[12] = fill(1, 12);
  input Integer jointCount[12] = fill(0, 12);
  input Integer jointKind[44] = fill(0, 44);
  input Integer positionStart[44] = fill(1, 44);
  input Real localPosition[12, 3] = zeros(12, 3);
  input Real localOrientation[12, 4] = zeros(12, 4);
  input Real localAnchor[44, 3] = zeros(44, 3);
  input Real localAxis[44, 3] = zeros(44, 3);
  output Real position[12, 3], orientation[12, 4];
  output Real anchor[44, 3], axis[44, 3];
protected
  Clock tick = Clock(1, 200);
  constant Integer parent[12] = {max(1, body - 1) for body in 1:12};
equation
  when tick then
    (position, orientation, anchor, axis) = Frames.worldFrames(sample(q), sample(qReference),
      parent, sample(firstJoint), sample(jointCount), sample(jointKind), sample(positionStart),
      sample(localPosition), sample(localOrientation), sample(localAnchor), sample(localAxis));
  end when;
end Agibot089KinematicBranch;
