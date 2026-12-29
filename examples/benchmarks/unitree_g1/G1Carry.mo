// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model G1Carry "G1 and the free 2 kg cuboid from the contact-start task"
  import Box = Rumoca.MultiBodyLie.BoxManifold;
  extends G1Tree(redeclare package Scene = G1CarryData);

  function boxPose "Geometry frame of the box relative to its free joint"
    input Real body[7];
    output Real geometry[10];
  algorithm
    geometry := Box.pose(body,{0.00055,-0.00205,0.0086,0.09049,0.51766,0.85052001,-0.02134,
      0.16887,0.16228,0.18169});
  end boxPose;

  output Real boxPoseResult[10];
  output Real cornerResult[13];
  output Real boxResult[28];
equation
  when tick then
    boxPoseResult = boxPose(sample(sampleValues[1:7]));
    cornerResult = Box.floorWitness(sample(sampleValues[1:10]),sample(index));
    boxResult = Box.capsulePoints(sample(sampleValues[1:8]),sample(sampleValues[9:18]));
  end when;
end G1Carry;
