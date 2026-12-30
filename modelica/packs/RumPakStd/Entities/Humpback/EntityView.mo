// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humpback;
model EntityView "Ocean actor bindings for the Humpback"
  parameter String kind="whale",label="Humpback whale";
  parameter String projections[5]={"Motion","Vocals","Presentation","Inspection","Training"};
  parameter String dependencies[1]={"MassProperties"};
  parameter Real length(unit="m")=10,nameHeight=2.2;
  parameter Real orbitAngle=-1.15,orbitTilt=.2,orbitDistance=14;
  parameter Real avoidanceRadius=7,impactRadius=3.2,impactMass=25000;
  parameter Real fishEnvelope[4]={5.50,2.9,1.6,8.0},mouthCut=1.05,fishOffset=-1.3;
  parameter Real diverEnvelope[6]={-1.2,0,0,5,1.45,1.45};
  parameter Real feedingInterval=3.2,autoFeedingInterval=5,pingRange=11;
  parameter String loadFields[2]={"swimmer.torque","swimmer.tailThrust"};
  parameter String jointNames[5]={"Spine3","Spine4","Tail","TopFlipper.L","TopFlipper.R"};
  parameter String jointLabels[5]={"Tail bend · front","Tail bend · rear","Fluke feather","Port flipper","Starboard flipper"};
  parameter String edgeMaterial="Ventral flukes",edgeBone="Tail",socket="HumpbackBlowholes";
  parameter Integer poseColumn=17,yawColumn=20,pitchColumn=21,stateColumn=24,rollColumn=35
    "Zero-based offsets in a committed harbor frame";
  parameter Integer surgeColumn=27,verticalColumn=28,tailColumn=31,swayColumn=38;
  parameter Integer wakeColumn=81,slot=0,contactType=1;
  parameter String surfaceInput="localSurface",restartInput="initialSwimmer";
  parameter String feedInput="whale";
  parameter Real restart[18]={2,-18,-3,1.7,0,0,0,0,0,0,0,0,0,0,0,0,0,0};
  parameter Real breachSeconds=25;
  parameter Integer restartColumn=0;
  parameter Real cloneSpacing[2]={7,-8};
  parameter String feedLabel="Engulf fish",manualLabel="Manual swim",buildLabel="Breach · Building speed";
  parameter Real buildSeconds=15.8,climbSeconds=22;
  parameter Integer jointChannels[5]={5,7,15,16,17};
end EntityView;
