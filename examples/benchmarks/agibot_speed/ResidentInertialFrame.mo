// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation
// Inertial-frame equations follow MuJoCo Warp 4.1.0, smooth.py.
// Copyright 2025 The Newton Developers.
model ResidentInertialFrame "Inertial center and orientation of one body"
  import Frames = Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;
  input Real position[3] = zeros(3), orientation[4] = {1, 0, 0, 0};
  input Real localCenter[3] = zeros(3), localOrientation[4] = {1, 0, 0, 0};
  output Real center[3] = Frames.transformPoint(position, orientation, localCenter);
  output Real principalOrientation[4] = Frames.multiplyQuaternion(orientation, localOrientation);
end ResidentInertialFrame;
