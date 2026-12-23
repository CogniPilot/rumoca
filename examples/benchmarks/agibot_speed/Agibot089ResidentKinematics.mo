// SPDX-License-Identifier: Apache-2.0
model Agibot089ResidentKinematics "A body and its optional joint on a SONIC 089 branch"
  import Frames = Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;

  function bodyFrame
    input Real parentPosition[3], parentOrientation[4];
    input Real localPosition[3], localOrientation[4];
    input Real localAnchor[3], localAxis[3];
    input Real q[7], referencePosition;
    input Integer kind "A fixed body uses -1, otherwise Warp's joint type";
    output Real frame[13] "Body position and quaternion, joint anchor and axis";
  protected
    Real pose[7], attachment[6];
  algorithm
    if kind == 0 then
      frame[1:3] := q[1:3];
      frame[4:7] := Frames.normalizeQuaternion(q[4:7]);
      frame[8:10] := q[1:3];
      frame[11:13] := localAxis;
    else
      pose := Frames.mountPose(parentPosition, parentOrientation, localPosition, localOrientation);
      attachment := zeros(6);
      if kind <> -1 then
        attachment := Frames.jointFrame(pose, localAnchor, localAxis);
        pose := Frames.displaceJoint(pose, attachment, localAnchor, localAxis, q[1:4], referencePosition, kind);
      end if;
      frame[1:3] := pose[1:3];
      frame[4:7] := Frames.normalizeQuaternion(pose[4:7], roundScalarSquare = true);
      frame[8:13] := attachment;
    end if;
  end bodyFrame;

  input Real parentPosition[3] = zeros(3), parentOrientation[4] = {1,0,0,0};
  input Real localPosition[3] = zeros(3), localOrientation[4] = {1,0,0,0};
  input Real localAnchor[3] = zeros(3), localAxis[3] = {0,0,1};
  input Real q[7] = zeros(7), referencePosition = 0;
  input Integer kind = -1;
  output Real frame[13] = bodyFrame(parentPosition, parentOrientation, localPosition, localOrientation,
    localAnchor, localAxis, q, referencePosition, kind);
end Agibot089ResidentKinematics;
