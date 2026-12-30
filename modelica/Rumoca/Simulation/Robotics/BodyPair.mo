// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation.Robotics;
model BodyPair "Collision shapes of one rigid body against those of another: balanced forces and torques at frame_a and frame_b"
  import Rumoca.Collision.{ShapeKind,bodiesWrench};
  import Rumoca.MultiBodyLie.{Forces,Interfaces,Types};
  parameter Integer nA(min = 0) "Number of shapes of the body at frame_a";
  parameter ShapeKind kindA[nA] = fill(ShapeKind.Sphere, nA) "Kind of each shape";
  parameter Real rA[nA, 3](each unit = "m") = zeros(nA, 3) "Origin of each shape, resolved in frame_a";
  parameter Real TA[nA, 3, 3] = {identity(3) for i in 1:nA} "Rotation from frame_a to each shape's frame";
  parameter Real sizeA[nA, 3](each unit = "m") = zeros(nA, 3) "Dimensions of each shape; their meaning is given by the kind";
  parameter Integer materialA[nA](each min = 1) = ones(nA) "Material row of each shape in the scene's table";
  parameter Integer groupA[nA](each min = 1) = ones(nA) "Collision group of each shape";
  parameter Integer nB(min = 0) "Number of shapes of the body at frame_b";
  parameter ShapeKind kindB[nB] = fill(ShapeKind.Sphere, nB) "Kind of each shape";
  parameter Real rB[nB, 3](each unit = "m") = zeros(nB, 3) "Origin of each shape, resolved in frame_b";
  parameter Real TB[nB, 3, 3] = {identity(3) for i in 1:nB} "Rotation from frame_b to each shape's frame";
  parameter Real sizeB[nB, 3](each unit = "m") = zeros(nB, 3) "Dimensions of each shape; their meaning is given by the kind";
  parameter Integer materialB[nB](each min = 1) = ones(nB) "Material row of each shape in the scene's table";
  parameter Integer groupB[nB](each min = 1) = ones(nB) "Collision group of each shape";
  input Real v0A[3](each unit = "m/s") "Velocity of the frame_a origin, world frame";
  input Real v0B[3](each unit = "m/s") "Velocity of the frame_b origin, world frame";
  outer Scene scene "The scene whose materials and groups the two bodies use";
  Interfaces.Frame_a frame_a;
  Interfaces.Frame_b frame_b;
  Forces.WorldForceAndTorque wrenchA(resolveInFrame = Types.ResolveInFrameB.world, animation = false);
  Forces.WorldForceAndTorque wrenchB(resolveInFrame = Types.ResolveInFrameB.world, animation = false);
  Real fA[3](each unit = "N") "Total contact force on the body at frame_a, world frame";
  Real tauA[3](each unit = "N.m") "Total contact torque on it about the frame_a origin, world frame";
  Real fB[3](each unit = "N") "Total contact force on the body at frame_b, world frame";
  Real tauB[3](each unit = "N.m") "Total contact torque on it about the frame_b origin, world frame";
initial equation
  for i in 1:nA loop
    assert(materialA[i] <= scene.nMaterials, "A body shape names a material row the scene does not have");
    assert(groupA[i] <= scene.nGroups, "A body shape names a collision group the scene does not have");
  end for;
  for i in 1:nB loop
    assert(materialB[i] <= scene.nMaterials, "A body shape names a material row the scene does not have");
    assert(groupB[i] <= scene.nGroups, "A body shape names a collision group the scene does not have");
  end for;
equation
  connect(frame_a, wrenchA.frame_b);
  connect(frame_b, wrenchB.frame_b);
  (fA, tauA, fB, tauB) = bodiesWrench(frame_a.r_0, frame_a.R.T, frame_a.R.w, v0A, kindA, rA, TA, sizeA, materialA, groupA,
    frame_b.r_0, frame_b.R.T, frame_b.R.w, v0B, kindB, rB, TB, sizeB, materialB, groupB,
    scene.k, scene.d, scene.mu, scene.eps, scene.v_eps, scene.collides);
  wrenchA.force = fA;
  wrenchA.torque = tauA;
  wrenchB.force = fB;
  wrenchB.torque = tauB;
end BodyPair;
