// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation
// Inertial-frame equations follow MuJoCo Warp 4.1.0, smooth.py and math.py.
// Copyright 2025 The Newton Developers.
model WarpInertialFrame "Body and attachment frame operators with Warp's CUDA contraction"
  import Frames = Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;

  function rotateInertialOffset
    input Real offset[3], orientation[4];
    output Real rotated[3];
  protected
    Real w, u[3];
  algorithm
    w := orientation[1];
    u := {orientation[2], orientation[3], orientation[4]};
    rotated := 2.0*((u*offset)*u) + (w*w - u*u)*offset;
    rotated := rotated + (2.0*w)*cross(u, offset);
  end rotateInertialOffset;

  function translateInertialCenter
    input Real position[3], rotatedOffset[3];
    output Real center[3];
  algorithm
    center := position + rotatedOffset;
  end translateInertialCenter;

  function principalAxes
    input Real orientation[4], localOrientation[4];
    output Real axes[4];
  algorithm
    axes := Frames.multiplyQuaternionWithSigns(orientation, localOrientation, false);
  end principalAxes;

  function lightTargetOffset
    input Real target[3], origin[3];
    output Real offset[3];
  algorithm
    offset := target - origin;
  end lightTargetOffset;

  function normalizeLightDirection
    input Real offset[3];
    output Real direction[3];
  protected
    Real magnitude;
  algorithm
    magnitude := sqrt(offset*offset);
    direction := if magnitude < 1.0e-15 then {1.0, 0.0, 0.0} else offset/magnitude;
  end normalizeLightDirection;

  input Real orientation[4] = {1, 0, 0, 0};
  input Real position[3] = zeros(3), offset[3] = zeros(3);
  input Real localOrientation[4] = {1, 0, 0, 0};
  input Real lightTarget[3] = {1, 0, 0};
  output Real rotatedOffset[3] = rotateInertialOffset(offset, orientation);
  output Real center[3] = translateInertialCenter(position, rotatedOffset);
  output Real principalOrientation[4] = principalAxes(orientation, localOrientation);
  output Real lightDirection[3] = normalizeLightDirection(lightTargetOffset(lightTarget, center));
end WarpInertialFrame;
