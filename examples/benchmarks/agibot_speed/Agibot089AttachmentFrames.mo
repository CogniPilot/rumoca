// SPDX-License-Identifier: Apache-2.0
// Attachment and light equations adapted from MuJoCo Warp 4.1.0, smooth.py and math.py.
// Copyright 2025 The Newton Developers.
// Copyright (c) 2026 NVIDIA CORPORATION & AFFILIATES. All rights reserved.
model Agibot089AttachmentFrames "Geometry, site and light frames for SONIC 089"
  import Frames = Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function lightDirection
    input Real target[3], origin[3], orientation[4], localDirection[3];
    input Boolean trackCenter;
    output Real direction[3];
  protected
    Real offset[3];
    Real magnitude;
  algorithm
    offset := if trackCenter then target - origin else Frames.transformDirection(orientation, localDirection);
    // Warp on sm86 rounds y squared first and fuses the x and z terms.
    magnitude := sqrt(fusedMultiplyAdd(offset[3], offset[3],
      fusedMultiplyAdd(offset[1], offset[1], offset[2]*offset[2])));
    direction := if magnitude < 1e-15 then {1, 0, 0} else offset / magnitude;
  end lightDirection;

  input Real position[3] = zeros(3), orientation[4] = {1, 0, 0, 0};
  input Real localPosition[3] = zeros(3), localOrientation[4] = {1, 0, 0, 0};
  input Real target[3] = zeros(3), localDirection[3] = {0, 0, -1};
  input Boolean trackCenter = false;
  output Real worldPosition[3] = Frames.transformPoint(position, orientation, localPosition);
  output Real worldOrientation[4] = Frames.multiplyQuaternion(orientation, localOrientation);
  output Real worldDirection[3] = lightDirection(target, worldPosition, orientation, localDirection, trackCenter);
end Agibot089AttachmentFrames;
