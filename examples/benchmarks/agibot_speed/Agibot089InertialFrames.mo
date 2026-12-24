// SPDX-License-Identifier: Apache-2.0
model Agibot089InertialFrames "Body inertial frame stage for the SONIC 089 rig"
  function inertialFrames
    import Frames = Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;
    input Real position[:, 3];
    input Real orientation[size(position, 1), 4];
    input Real localCenter[size(position, 1), 3];
    input Real localOrientation[size(position, 1), 4];
    output Real pose[size(position, 1), 7] "Inertial center followed by scalar-first quaternion";
  algorithm
    pose := {cat(1, Frames.transformPoint(position[body, :], orientation[body, :], localCenter[body, :]),
      Frames.multiplyQuaternion(orientation[body, :], localOrientation[body, :]))
      for body in 1:size(position, 1)};
  end inertialFrames;

  input Real position[47, 3] = zeros(47, 3);
  input Real orientation[47, 4] = zeros(47, 4);
  input Real localCenter[47, 3] = zeros(47, 3);
  input Real localOrientation[47, 4] = zeros(47, 4);
  output Real pose[47, 7] = inertialFrames(position, orientation, localCenter, localOrientation);
end Agibot089InertialFrames;
