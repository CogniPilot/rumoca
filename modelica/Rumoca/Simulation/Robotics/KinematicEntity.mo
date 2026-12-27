// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.Simulation.Robotics;
model KinematicEntity "Prescribed independent coordinates for a mechanism without mass properties"
  import Quat = Rumoca.LieGroups.SO3.Quat;
  replaceable record RigData = Rumoca.MultiBodyLie.FloatingTree constrainedby Rumoca.MultiBodyLie.FloatingTree;
  parameter RigData rig;
  extends SampledBody(final nSites=1,final linkCount=rig.bodies);
  input Real angle[rig.joints]=rig.initialPosition[8:end] "Independent angles in radians";
  input Real rootPosition[3]=spawn.positionENU+Quat.to_DCM(spawn.orientation)*rig.initialPosition[1:3];
  input Real rootQuaternion[4]=Quat.product(spawn.orientation,rig.initialPosition[4:7]);
  output Real bodyPosition[rig.bodies,3], bodyRotation[rig.bodies,3,3];
  output Real jointPosition[rig.bodies-1];
  output Real closureError[rig.closures.count,6];
equation
  jointPosition={rig.multiplier[i+6]*angle[rig.coordinate[i+6]-6]+rig.angleOffset[i] for i in 1:rig.bodies-1};
  (bodyPosition,bodyRotation)=Rumoca.MultiBodyLie.Math.revoluteTreePose(
    rig.parent,rig.offset,rig.mount,rig.axis,jointPosition,rootPosition,Quat.to_DCM(Quat.normalize(rootQuaternion)));
  closureError=if rig.closures.count>0 then
    Rumoca.MultiBodyLie.LoopClosure.residual(rig.closures,bodyPosition,bodyRotation) else zeros(0,6);
  sites[1,:]=rootPosition;
  rendered.pose.q=Quat.normalize(rootQuaternion);
  rendered.linkPose=linkTransforms(bodyPosition,bodyRotation);
end KinematicEntity;
