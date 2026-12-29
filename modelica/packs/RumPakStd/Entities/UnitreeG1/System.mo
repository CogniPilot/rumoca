// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within RumPakStd.Entities.UnitreeG1;
model System "World-coupled G1 entity with a constrained MultiBodyLie plant"
  extends Rumoca.Simulation.Robotics.SampledBody(final nSites=1,final linkCount=30);
  input Real target[29](each unit="rad") = Data.home[8:36];
  input Real footFriction = -1 "Negative selects the authored sole material";
  input Real torsoOffset[3](each unit="m") = zeros(3);
  parameter Real initialVelocity[35] = zeros(35);
  output Integer count, pairId[64], endpoint[64];
protected
  ArticulatedPlant plant(
    initialPosition=cat(1,spawn.positionENU+Data.home[1:3],spawn.orientation,Data.home[8:36]),
    initialVelocity=initialVelocity,target=target,gravity={0,0,-world.g},torsoOffset=torsoOffset,
    activeContacts=count,contactBody=pairs[:,2],contactOtherBody=pairs[:,1],
    contactDimension=dimension,contactPoint=point,contactNormal=basis[:,1,:],
    contactTangent1=basis[:,2,:],contactTangent2=basis[:,3,:],contactGap=gap,contactFriction=friction);
  Integer pairs[64,2], dimension[64];
  Real point[64,3], basis[64,3,3], gap[64], friction[64];

  function sampleScene "Collect self contacts and a local horizontal terrain patch in ENU"
    input Real position[30,3], orientation[30,4], terrain, footFriction;
    output Integer count, ids[64], slots[64];
    output Real gap[64];
    output Integer pairs[64,2], dimension[64];
    output Real point[64,3], basis[64,3,3], friction[64];
  protected
    Real localPosition[30,3];
  algorithm
    localPosition := position;
    localPosition[:,3] := position[:,3]-fill(terrain,30);
    (count,ids,slots,gap,pairs,dimension,point,basis,friction) :=
      Constrained.manifold(localPosition,orientation,footFriction);
    for i in 1:count loop
      point[i,3] := point[i,3]+terrain;
    end for;
  end sampleScene;
equation
  sites[1,:] = plant.position[1:3];
  when sample(Data.stepSize,Data.stepSize) then
    (count,pairId,endpoint,gap,pairs,dimension,point,basis,friction) =
      sampleScene(pre(plant.linkPosition),pre(plant.linkOrientation),
        world.terrain({pre(plant.position[i]) for i in 1:3},time,world.data),footFriction);
  end when;
  rendered.pose.q = plant.linkOrientation[1,:];
  rendered.linkPose = cat(2,plant.linkPosition,plant.linkOrientation);
end System;
