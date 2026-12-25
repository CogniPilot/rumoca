// SPDX-License-Identifier: Apache-2.0
model Agibot089ResidentKinematics "A body and its optional joint on a SONIC 089 branch"
  import Frames = Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;

  input Real parentPosition[3] = zeros(3), parentOrientation[4] = {1,0,0,0};
  input Real localPosition[3] = zeros(3), localOrientation[4] = {1,0,0,0};
  input Real localAnchor[3] = zeros(3), localAxis[3] = {0,0,1};
  input Real q[7] = zeros(7), referencePosition = 0;
  input Integer kind = -1;
  output Real frame[13] = Frames.bodyFrame(parentPosition, parentOrientation, localPosition, localOrientation,
    localAnchor, localAxis, q, referencePosition, kind);
end Agibot089ResidentKinematics;
