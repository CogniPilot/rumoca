// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.MovingCompany;
partial model AgibotHandling "A3 links exchange wrenches with a free carton through the world"
  import Kind = Rumoca.Collision.ShapeKind;
  import A3 = RumPakStd.Entities.AgibotA3Ultra;
  import Links = Rumoca.Simulation.Robotics.LinkContact;
  parameter A3.Geometry rig "P1 profile including both hands";
  function approachPose "Place the lowest sole sphere on a level approach without altering joint angles"
    import Quat = Rumoca.LieGroups.SO3.Quat;
    input A3.Geometry geometry;
    input Real xy[2];
    input Real clearance(unit="m")=0 "Initial signed gap above the approach";
    output Real pose[geometry.joints+7];
  protected
    Real angle[geometry.bodies-1];
    Real origin[geometry.bodies,3];
    Real rotation[geometry.bodies,3,3];
    Real bottom;
    Integer foot;
  algorithm
    pose := geometry.initialPosition;
    pose[1:3] := {xy[1],xy[2],0};
    angle := {geometry.multiplier[i+6]*pose[geometry.coordinate[i+6]+1]+geometry.angleOffset[i]
      for i in 1:geometry.bodies-1};
    (origin,rotation) := Rumoca.MultiBodyLie.Math.revoluteTreePose(geometry.parent,
      geometry.offset,geometry.mount,geometry.axis,angle,pose[1:3],Quat.to_DCM(Quat.normalize(pose[4:7])));
    bottom := Modelica.Constants.inf;
    for i in 1:geometry.spheres loop
      foot := geometry.sphereBody[i];
      bottom := min(bottom,origin[foot,3]+rotation[foot,3,:]*geometry.sphereCentre[i,:]
        -geometry.sphereRadius[i]);
    end for;
    pose[3] := clearance-bottom;
  end approachPose;

  parameter Real startPose[rig.joints+7]=approachPose(rig,Layout.approach);
  parameter Real startRate[rig.joints+6]=zeros(rig.joints+6);
  input Real command[rig.joints]=zeros(rig.joints) "Actuator effort at independent joints";
  extends Handling(final nHands=rig.shellCount,final handLink=rig.shellBody,
    final handKind={if rig.shellBox[i] then Kind.Box else Kind.Capsule for i in 1:rig.shellCount},
    final handR=rig.shellR,final handT=rig.shellT,final handSize=rig.shellSize);

  model Carrier
    extends A3.System(final useSolidObstacles=true);
    output Real hingeAxis[bodyCount-1,3]=jointAxis;
  end Carrier;
  Carrier robot(rig=rig,initialPosition=startPose,initialVelocity=startRate,
    effort=cat(1,zeros(6),command)+reaction);
  output Real reaction[rig.joints+6] "Contact load, including force and moment on the free base";
  output Real powerError "Power discrepancy between joint and shell coordinates in watts";
protected
  Real twists[nHands,6];
initial equation
  assert(nHands>0,"Import the hand collision shapes with the AgiBot profile");
equation
  twists=Links.motion(handLink,rig.parent,robot.bodyPosition,robot.bodyRotation[1,:,:],
    robot.hingeAxis,rig.coordinate,rig.multiplier,robot.velocity);
  for i in 1:nHands loop
    hands[i].position=robot.bodyPosition[handLink[i],:];
    hands[i].rotation=robot.bodyRotation[handLink[i],:,:];
    hands[i].velocity=twists[i,1:3];
    hands[i].spin=twists[i,4:6];
  end for;
  reaction=Links.effort(rig.joints+6,handLink,rig.parent,robot.bodyPosition,robot.bodyRotation[1,:,:],
    robot.hingeAxis,rig.coordinate,rig.multiplier,{hands[i].wrench for i in 1:nHands});
  powerError=reaction*robot.velocity-sum(twists[i,:]*hands[i].wrench for i in 1:nHands);
end AgibotHandling;
