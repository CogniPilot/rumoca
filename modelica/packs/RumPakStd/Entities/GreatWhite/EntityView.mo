// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.GreatWhite;
model EntityView "Ocean actor bindings for the Great White"
  parameter String kind="shark",label="Great white shark";
  parameter Real length=4.8,nameHeight=1.35;
  parameter Real orbitAngle=-1.15,orbitTilt=.12,orbitDistance=6;
  parameter Real avoidanceRadius=2.6,impactRadius=1.6,impactMass=870;
  parameter Real mouthCut=.55,fishOffset=0;
  parameter Real fishAlert=6.2,diverRange=2.8,jointLength=.19;
  parameter Integer contactJoints[6]={202,70,72,319,320,321},flexFallback=201
    "Zero-based pose channels and the legacy common angle for the paired fins";
  parameter String contactBones[6]={"Spine2","Spine3","Tail","Bone","Bone001","Face"}
    "Rig frames indexed by Rumoca.Marine.Wildlife.SwimmerHulls.joint";
  parameter Real feedingInterval=1.2,autoFeedingInterval=3,pingRange=7;
  parameter String feedLabel="Bite",buildLabel="Breach · Target 15 m/s";
  parameter Real buildSeconds=5,climbSeconds=7,breachSeconds=10;
  parameter String loadFields[3]={"whiteShark.peduncleTorque","whiteShark.tailX","whiteShark.tailY"};
  parameter Integer poseColumn=9,yawColumn=12,pitchColumn=67,rollColumn=203;
  parameter Integer surgeColumn=65,verticalColumn=66,swayColumn=74;
  parameter Integer wakeColumn=141,slot=1,contactType=2;
  parameter String surfaceInput="sharkSurface",restartInput="initialState";
  parameter Integer restartColumn=9,stateColumn=0;
  parameter Real restart[17]={0,-28,6,0,2,-25,2,6,0,9,-12,-4,0,-.06,0,0,0};
  parameter Real cloneSpacing[2]={5,-6};
end EntityView;
