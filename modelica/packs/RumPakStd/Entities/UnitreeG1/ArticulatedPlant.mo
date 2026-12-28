// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within RumPakStd.Entities.UnitreeG1;
model ArticulatedPlant "200 Hz G1 consuming the ECS contact rows at its articulated pose"
  import Tree = Rumoca.MultiBodyLie;
  extends Rumoca.Simulation.Robotics.SurfaceContactInputs(final contactCapacity=64);

  parameter Real initialPosition[36] = Data.home;
  parameter Real initialVelocity[35] = zeros(35);
  input Real target[29](each unit="rad") = Data.home[8:36];
  input Real gravity[3](each unit="m/s2") = Data.gravity;
  input Real torsoOffset[3](each unit="m") = zeros(3);
  input Integer contactOtherBody[64] = fill(0,64) "Zero for a fixed surface";
  input Integer contactDimension[64] = fill(1,64);
  input Real contactTangent1[64,3] = zeros(64,3), contactTangent2[64,3] = zeros(64,3);
  input Real contactFriction[64] = zeros(64);

  discrete output Real position[36](start=initialPosition,each fixed=true);
  discrete output Real velocity[35](start=initialVelocity,each fixed=true);
  discrete output Real warm[35](each start=0,each fixed=true);
  output Integer iterations(start=0,fixed=true), contacts(start=0,fixed=true);
  output Integer rows(start=0,fixed=true), limits(start=0,fixed=true);
  output Real linkPosition[30,3], linkOrientation[30,4];
protected
  Real worldAxis[29,3], rotation[30,3,3];

  function advanceSample "Advance the same rows and implicit damping as Constrained.advance"
    input Real q[36], v[35], a[35], target[29], torsoOffset[3], gravity[3];
    input Real position[30,3], orientation[30,4], axis[29,3], rotation[30,3,3];
    input Integer count, body[64], other[64], dimension[64];
    input Real point[64,3], normal[64,3], first[64,3], second[64,3], friction[64], gap[64];
    output Real nextPosition[36], nextVelocity[35], nextWarm[35];
    output Integer iterations, contacts, rows, limits;
  protected
    Real mass[35,35], force[35], rate[35];
    Real J[93,3,Data.maxContactColumns], mu[93], weight[192], reference[192];
    Integer column[93,Data.maxContactColumns], edges[93], pairs[64,2];
    Real basis[64,3,3];
  algorithm
    assert(count >= 0 and count <= 64, "Invalid contact count");
    contacts := count;
    pairs := fill(0,64,2);
    basis := zeros(64,3,3);
    for i in 1:count loop
      assert(body[i]>=1 and body[i]<=30 and other[i]>=0 and other[i]<=30 and other[i]<>body[i],
        "Contact must name two distinct links or a link and the world");
      pairs[i,:] := {other[i],body[i]};
      basis[i,1,:] := normal[i,:];
      basis[i,2,:] := first[i,:];
      basis[i,3,:] := second[i,:];
    end for;
    (mass,force,J,column,edges,mu,weight,reference,rows,limits) := Constrained.systemAtPose(
      q,v,target,torsoOffset,gravity,position,orientation,axis,rotation,
      contacts,pairs,dimension,point,basis,friction,gap);
    (nextWarm,rate,iterations) := Tree.UnilateralNewton.solve(mass,force,a,J,column,edges,
      mu,weight,reference,rows,Data.meanInertia,10,1e-8,limits);
    (nextPosition,nextVelocity) := Constrained.integrateRate(q,v,mass,rate);
  end advanceSample;
equation
  (linkPosition,linkOrientation,worldAxis,rotation) = Tree.FusedKinematics.poses(
    Data.parent,Data.offset,Data.mountOrientation,Data.axis,position,
    1/sqrt(Tree.FusedKinematics.normSquared(position[4:7])));
  when sample(Data.stepSize,Data.stepSize) then
    (position,velocity,warm,iterations,contacts,rows,limits) = advanceSample(
      pre(position),pre(velocity),pre(warm),target,torsoOffset,gravity,
      pre(linkPosition),pre(linkOrientation),pre(worldAxis),pre(rotation),
      activeContacts,contactBody,contactOtherBody,contactDimension,
      contactPoint,contactNormal,contactTangent1,contactTangent2,contactFriction,contactGap);
  end when;
end ArticulatedPlant;
