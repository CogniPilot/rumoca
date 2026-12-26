// SPDX-License-Identifier: Apache-2.0
// Joint poses and parallel composition adapted from MuJoCo Warp 4.2.0, smooth.py and forward.py.
// Copyright 2025 The Newton Developers
// Copyright 2026 CogniPilot Foundation
model Agibot089KinematicsLanes "One joint per lane on the awake SONIC 089 tree"
  import Rumoca.Benchmarks.MuJoCo.Warp.Integration;
  import Rumoca.MathUtilities.fusedMultiplyAdd;
  import Frames = Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;

  input Real localPosition[3] = zeros(3), localOrientation[4] = {1,0,0,0};
  input Real localAnchor[3] = zeros(3), localAxis[3] = {0,0,1};
  input Real q[7] = zeros(7), referencePosition = 0;
  input Real velocity[6] = zeros(6), stepSize = 0.005, scale = 1;
  input Integer kind = -1;
  input Real ancestor[7] = {0,0,0,1,0,0,0};
  input Real relativePose[7] = {0,0,0,1,0,0,0};
  input Real attachment[6] = zeros(6);
protected
  function laneFrame "Position, quaternion, and joint frame relative to the parent lane"
    input Real position[3], orientation[4], anchor[3], axis[3];
    input Real coordinates[7], reference;
    input Integer jointType;
    output Real frame[13];
  protected
    Real pose[7], joint[6];
  algorithm
    if jointType == 0 then
      pose := coordinates;
      joint[1:3] := coordinates[1:3];
      joint[4:6] := axis;
    else
      pose[1:3] := position;
      pose[4:7] := orientation;
      joint := zeros(6);
      if jointType <> -1 then
        joint[1:3] := Frames.transformDirection(orientation, anchor) + position;
        joint[4:6] := Frames.transformDirection(orientation, axis);
        pose := Frames.displaceJoint(pose, joint, anchor, axis, coordinates[1:4], reference, jointType);
      end if;
    end if;
    frame[1:3] := pose[1:3];
    frame[4:7] := Frames.normalizeQuaternion(pose[4:7]);
    frame[8:13] := joint;
  end laneFrame;

  function compose "Double the ancestor distance without renormalizing intermediate products"
    input Real parent[7], child[7];
    output Real pose[7];
  algorithm
    pose := Frames.mountPose(parent[1:3], parent[4:7], child[1:3], child[4:7]);
  end compose;

  function finish "Normalize every lane after the last composition, including the root"
    input Real pose[7];
    output Real orientation[4];
  algorithm
    orientation := Frames.normalizeQuaternion(pose[4:7]);
  end finish;

  function jointWorld "Lift a local attachment using the final pose of its immediate parent"
    input Real parent[7], joint[6];
    output Real world[6];
  algorithm
    world[1:3] := Frames.composeDirection(parent[4:7], joint[1:3]) + parent[1:3];
    world[4:6] := Frames.composeDirection(parent[4:7], joint[4:6]);
  end jointWorld;

  function nextJoint "Warp 4.2 scales velocity before the fused position update"
    input Real position[7], velocity[6], stepSize, scale;
    input Integer jointType;
    output Real next[7];
  algorithm
    next := position;
    if jointType == 0 then
      for i in 1:3 loop
        next[i] := fusedMultiplyAdd(stepSize, velocity[i]*scale, position[i]);
      end for;
      next[4:7] := Integration.integrateQuaternion(position[4:7], velocity[4:6]*scale, stepSize);
    elseif jointType == 1 then
      next[1:4] := Integration.integrateQuaternion(position[1:4], velocity[1:3]*scale, stepSize);
    else
      next[1] := fusedMultiplyAdd(stepSize, velocity[1]*scale, position[1]);
    end if;
  end nextJoint;
public
  output Real relativeFrame[13] = laneFrame(localPosition, localOrientation, localAnchor,
    localAxis, q, referencePosition, kind);
  output Real product[7] = compose(ancestor, relativePose);
  output Real finalOrientation[4] = finish(relativePose);
  output Real jointFrame[6] = jointWorld(ancestor, attachment);
  output Real nextPosition[7] = nextJoint(q, velocity, stepSize, scale, kind);
end Agibot089KinematicsLanes;
