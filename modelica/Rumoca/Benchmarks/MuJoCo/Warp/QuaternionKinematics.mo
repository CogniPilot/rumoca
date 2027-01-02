// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation
// Portions Copyright 2025 The Newton Developers
within Rumoca.Benchmarks.MuJoCo.Warp;
package QuaternionKinematics "Body and joint frames in Warp CUDA arithmetic order"
  import Rumoca.MathUtilities.fusedMultiplyAdd;
  import Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry.crossProduct;

  function worldFrames "Evaluate an awake rigid-body tree in parent-first order"
    input Real q[:];
    input Real qReference[size(q, 1)];
    input Integer parent[:] "Body 1 is the world, each child follows its parent";
    input Integer firstJoint[size(parent, 1)];
    input Integer jointCount[size(parent, 1)];
    input Integer jointKind[:] "Free, ball, slide and hinge are 0 through 3";
    input Integer positionStart[size(jointKind, 1)];
    input Real localPosition[size(parent, 1), 3];
    input Real localOrientation[size(parent, 1), 4] "Scalar-first body mount quaternions";
    input Real localAnchor[size(jointKind, 1), 3];
    input Real localAxis[size(jointKind, 1), 3];
    output Real position[size(parent, 1), 3];
    output Real orientation[size(parent, 1), 4];
    output Real anchor[size(jointKind, 1), 3];
    output Real axis[size(jointKind, 1), 3];
  protected
    Integer nBody = size(parent, 1);
    Integer nJoint = size(jointKind, 1);
    Integer ancestor;
    Integer joint;
    Integer start;
    Integer kind;
    Boolean freeBody;
    Real pose[7];
    Real attachment[6];
    Real coordinates[4];
  algorithm
    assert(nBody >= 1, "The world body is required");
    position := zeros(nBody, 3);
    orientation := zeros(nBody, 4);
    orientation[1, 1] := 1;
    anchor := zeros(nJoint, 3);
    axis := zeros(nJoint, 3);
    for body in 2:nBody loop
      joint := firstJoint[body];
      freeBody := false;
      if jointCount[body] == 1 then
        freeBody := jointKind[joint] == 0;
      end if;
      if freeBody then
        start := positionStart[joint];
        position[body, :] := q[start:start + 2];
        orientation[body, :] := normalizeQuaternion(q[start + 3:start + 6]);
        anchor[joint, :] := position[body, :];
        axis[joint, :] := localAxis[joint, :];
      else
        ancestor := parent[body];
        pose := mountPose(position[ancestor, :], orientation[ancestor, :],
          localPosition[body, :], localOrientation[body, :]);
        for offset in 0:nJoint - 1 loop
          if offset >= jointCount[body] then
            break;
          end if;
          joint := firstJoint[body] + offset;
          start := positionStart[joint];
          kind := jointKind[joint];
          attachment := jointFrame(pose, localAnchor[joint, :], localAxis[joint, :]);
          anchor[joint, :] := attachment[1:3];
          axis[joint, :] := attachment[4:6];
          coordinates := if kind == 1 then {q[start], q[start + 1], q[start + 2], q[start + 3]}
            else {q[start], 0, 0, 0};
          pose := displaceJoint(pose, attachment, localAnchor[joint, :], localAxis[joint, :],
            coordinates, if kind == 1 then 0 else qReference[start], kind);
        end for;
        position[body, :] := pose[1:3];
        orientation[body, :] := normalizeQuaternion(pose[4:7], roundScalarSquare = true);
      end if;
    end for;
    annotation(Documentation(info = "<html>
<p>Evaluates the world-space poses for an awake rigid-body tree with
fixed bodies and free, ball, slide, and hinge joints. The parent-first
order computes each body's pose once. Each joint anchor and axis is
transformed before its own displacement is applied.</p>
<p>The Binary32 operation order follows
<a href=\"https://github.com/google-deepmind/mujoco_warp/blob/v4.1.0/mujoco_warp/_src/smooth.py#L67\">MuJoCo Warp's CUDA kinematics</a>.
The free-joint quaternion and the final non-free body quaternion
have different square accumulation orders after CUDA contraction.</p>
<p>Transforming the mount, joint, and inertial frames rounds different
terms of the quaternion-vector product before the fused operations.
After a hinge displacement, the anchor correction rounds the x terms of
both inner products first.</p>
</html>"));
  end worldFrames;

  function bodyFrame "One fixed body or single-joint frame on a parent-first branch"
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
      frame[4:7] := normalizeQuaternion(q[4:7]);
      frame[8:10] := q[1:3];
      frame[11:13] := localAxis;
    else
      pose := mountPose(parentPosition, parentOrientation, localPosition, localOrientation);
      attachment := zeros(6);
      if kind <> -1 then
        attachment := jointFrame(pose, localAnchor, localAxis);
        pose := displaceJoint(pose, attachment, localAnchor, localAxis, q[1:4], referencePosition, kind);
      end if;
      frame[1:3] := pose[1:3];
      frame[4:7] := normalizeQuaternion(pose[4:7], roundScalarSquare = true);
      frame[8:13] := attachment;
    end if;
  end bodyFrame;

  function mountPose "Body position and scalar-first quaternion before joint motion"
    input Real parentPosition[3], parentOrientation[4];
    input Real localPosition[3], localOrientation[4];
    output Real pose[7];
  algorithm
    pose[1:3] := rotateVector(parentOrientation, localPosition,
      roundFirstXSquare = false, roundScaledVector = true) + parentPosition;
    pose[4:7] := multiplyQuaternion(parentOrientation, localOrientation);
  end mountPose;

  function jointFrame "World anchor and axis before joint motion"
    input Real pose[7], localAnchor[3], localAxis[3];
    output Real attachment[6];
  algorithm
    attachment[1:3] := rotateVector(pose[4:7], localAnchor,
      roundFirstXSquare = true, roundScaledVector = false) + pose[1:3];
    attachment[4:6] := rotateVector(pose[4:7], localAxis,
      roundFirstXSquare = true, roundScaledVector = false);
  end jointFrame;

  function displaceJoint "Apply one ball, slide, or hinge joint to the unnormalized body pose"
    input Real pose[7], attachment[6], localAnchor[3], localAxis[3];
    input Real coordinates[4], referencePosition;
    input Integer kind;
    output Real displaced[7];
  protected
    Real position[3], rotation[4], jointRotation[4];
  algorithm
    if kind == 2 then
      rotation := pose[4:7];
      for component in 1:3 loop
        position[component] := fusedMultiplyAdd(attachment[3 + component],
          coordinates[1] - referencePosition, pose[component]);
      end for;
    else
      assert(kind == 1 or kind == 3, "Only a sole joint of a body may be free");
      jointRotation := if kind == 1 then normalizeQuaternion(coordinates)
        else axisAngle(localAxis, 0.5*(coordinates[1] - referencePosition));
      rotation := multiplyQuaternion(pose[4:7], jointRotation);
      position := attachment[1:3] - rotateVector(rotation, localAnchor,
        roundFirstXSquare = kind == 3, roundScaledVector = true,
        roundFirstXProjection = kind == 3);
    end if;
    displaced[1:3] := position;
    displaced[4:7] := rotation;
  end displaceJoint;

  function inertialFrames "Transform body-local centers and principal axes to world frames"
    input Real position[:, 3];
    input Real orientation[size(position, 1), 4];
    input Real localCenter[size(position, 1), 3];
    input Real localOrientation[size(position, 1), 4];
    output Real center[size(position, 1), 3];
    output Real principalOrientation[size(position, 1), 4];
  algorithm
    for body in 1:size(position, 1) loop
      center[body, :] := transformPoint(position[body, :], orientation[body, :], localCenter[body, :]);
      principalOrientation[body, :] := multiplyQuaternion(orientation[body, :], localOrientation[body, :]);
    end for;
  end inertialFrames;

  function transformPoint "Transform a body-fixed point into the world frame"
    input Real position[3];
    input Real orientation[4] "Scalar-first body quaternion";
    input Real local[3];
    output Real world[3];
  algorithm
    world := position + transformDirection(orientation, local);
  end transformPoint;

  function transformDirection "Rotate a body-fixed direction into the world frame"
    input Real orientation[4];
    input Real local[3];
    output Real world[3];
  algorithm
    world := rotateVector(orientation, local,
      roundFirstXSquare = false, roundScaledVector = false);
  end transformDirection;

  function composeDirection "Warp 4.2 lane composition rounds the scaled vector before adding the projection"
    input Real orientation[4];
    input Real local[3];
    output Real world[3];
  algorithm
    world := rotateVector(orientation, local,
      roundFirstXSquare = false, roundScaledVector = true);
  end composeDirection;

  function axisAngle "Form a scalar-first quaternion from a unit axis and half angle"
    input Real axis[3];
    input Real halfAngle;
    output Real rotation[4];
  protected
    Real s;
  algorithm
    s := sin(halfAngle);
    rotation := {cos(halfAngle), axis[1]*s, axis[2]*s, axis[3]*s};
  end axisAngle;

  function rotationMatrix "Convert a scalar-first quaternion in Warp CUDA operation order"
    input Real orientation[4];
    output Real rotation[3, 3];
  protected
    Real w;
    Real x;
    Real y;
    Real z;
    Real wx;
    Real wy;
    Real wz;
    Real wMinusX;
  algorithm
    w := orientation[1];
    x := orientation[2];
    y := orientation[3];
    z := orientation[4];
    wx := w*x;
    wy := w*y;
    wz := w*z;
    wMinusX := fusedMultiplyAdd(w, w, -x*x);
    rotation[1, 1] := fusedMultiplyAdd(-z, z, fusedMultiplyAdd(-y, y, fusedMultiplyAdd(w, w, x*x)));
    rotation[1, 2] := 2*fusedMultiplyAdd(x, y, -wz);
    rotation[1, 3] := 2*fusedMultiplyAdd(x, z, wy);
    rotation[2, 1] := 2*fusedMultiplyAdd(x, y, wz);
    rotation[2, 2] := fusedMultiplyAdd(-z, z, fusedMultiplyAdd(y, y, wMinusX));
    rotation[2, 3] := 2*fusedMultiplyAdd(y, z, -wx);
    rotation[3, 1] := 2*fusedMultiplyAdd(x, z, -wy);
    rotation[3, 2] := 2*fusedMultiplyAdd(y, z, wx);
    rotation[3, 3] := fusedMultiplyAdd(z, z, fusedMultiplyAdd(-y, y, wMinusX));
  end rotationMatrix;

  function normalizeQuaternion "Normalize by one reciprocal of the fused norm"
    input Real q[4];
    input Boolean roundScalarSquare = false;
    output Real unit[4];
  protected
    Real squares;
    Real length;
  algorithm
    squares := if roundScalarSquare then fusedMultiplyAdd(q[2], q[2], q[1]*q[1])
      else fusedMultiplyAdd(q[1], q[1], q[2]*q[2]);
    squares := fusedMultiplyAdd(q[3], q[3], squares);
    squares := fusedMultiplyAdd(q[4], q[4], squares);
    length := sqrt(squares);
    unit := if length > 0.0 then q*(1.0/length) else {0.0, 0.0, 0.0, 1.0};
  end normalizeQuaternion;

  function multiplyQuaternion "Multiply scalar-first quaternions with explicit fusion"
    input Real a[4];
    input Real b[4];
    output Real product[4];
  algorithm
    product := multiplyQuaternionWithSigns(a, b, true);
  end multiplyQuaternion;

  function frameProduct "Warp 3.8.1 fuses the second product in the two sums in smooth.py"
    input Real a[4], b[4];
    input Integer fuseSecond;
    output Real product[4];
  algorithm
    product := multiplyQuaternion(a,b);
    if fuseSecond == 1 then
      product[2] := fusedMultiplyAdd(-a[4],b[3],fusedMultiplyAdd(a[3],b[4],
        fusedMultiplyAdd(a[2],b[1],a[1]*b[2])));
      product[4] := fusedMultiplyAdd(a[4],b[1],fusedMultiplyAdd(-a[3],b[2],
        fusedMultiplyAdd(a[2],b[3],a[1]*b[4])));
    end if;
  end frameProduct;

  function multiplyQuaternionWithSigns
    input Real a[4], b[4];
    input Boolean negateRightFactor;
    output Real product[4];
  protected
    Real left[4], right[4];
    Real w, x, y, z;
    Real firstTerm, thirdTerm;
  algorithm
    left := if negateRightFactor then a else -a;
    right := if negateRightFactor then -b else b;
    firstTerm := if negateRightFactor then (-a[2])*b[2] else -(a[2]*b[2]);
    thirdTerm := if negateRightFactor then (-a[2])*b[4] else -(a[2]*b[4]);
    w := fusedMultiplyAdd(left[4], right[4], fusedMultiplyAdd(left[3], right[3],
      fusedMultiplyAdd(a[1], b[1], firstTerm)));
    x := fusedMultiplyAdd(left[4], right[3], fusedMultiplyAdd(a[3], b[4],
      fusedMultiplyAdd(a[1], b[2], a[2]*b[1])));
    y := fusedMultiplyAdd(a[4], b[2], fusedMultiplyAdd(a[3], b[1],
      fusedMultiplyAdd(a[1], b[3], thirdTerm)));
    z := fusedMultiplyAdd(a[4], b[1], fusedMultiplyAdd(left[3], right[2],
      fusedMultiplyAdd(a[1], b[4], a[2]*b[3])));
    product := {w, x, y, z};
  end multiplyQuaternionWithSigns;

protected
  function rotateVector "Rotate a vector with the contraction order of the caller's Warp kernel"
    input Real orientation[4];
    input Real vector[3];
    input Boolean roundFirstXSquare;
    input Boolean roundScaledVector;
    input Boolean roundFirstXProjection = false;
    output Real rotated[3];
  protected
    Real w;
    Real u[3];
    Real squares;
    Real projection;
    Real scale;
    Real product;
    Real base;
    Real axisCross[3];
  algorithm
    w := orientation[1];
    u := orientation[2:4];
    squares := if roundFirstXSquare then fusedMultiplyAdd(u[2], u[2], u[1]*u[1])
      else fusedMultiplyAdd(u[1], u[1], u[2]*u[2]);
    squares := fusedMultiplyAdd(u[3], u[3], squares);
    projection := if roundFirstXProjection then fusedMultiplyAdd(vector[2], u[2], vector[1]*u[1])
      else fusedMultiplyAdd(vector[1], u[1], vector[2]*u[2]);
    projection := fusedMultiplyAdd(vector[3], u[3], projection);
    scale := fusedMultiplyAdd(w, w, -squares);
    axisCross := crossProduct(u, vector);
    for component in 1:3 loop
      product := projection*u[component];
      base := if roundScaledVector then fusedMultiplyAdd(product, 2, scale*vector[component])
        else fusedMultiplyAdd(scale, vector[component], 2*product);
      rotated[component] := fusedMultiplyAdd(w + w, axisCross[component], base);
    end for;
  end rotateVector;
  annotation(Documentation(info="<html>
<p>For a scalar-first body quaternion,
<a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics.transformDirection\">transformDirection</a>
rotates a local vector into world axes.
<a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics.transformPoint\">transformPoint</a>
also adds the body position. With identity orientation a local zero point maps to the
body position, while a zero direction stays zero.</p>
</html>"));
end QuaternionKinematics;
