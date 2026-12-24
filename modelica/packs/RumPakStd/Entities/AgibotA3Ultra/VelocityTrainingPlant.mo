// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.AgibotA3Ultra;
partial model VelocityTrainingPlant "Fixed-step flat-ground velocity tracking for the A3 Ultra P1.0"
  import Integration = Rumoca.MultiBodyLie.Integration;
  import Quat = Rumoca.LieGroups.SO3.Quat;
  extends Plant(final contactCapacity=if enableGeometryContact then 26 else 1, final contactMargin=0.003,
    final useImplicitStep=true, final useCoupledContact=true, deferFreeAcceleration=true,
    redeclare final function queryScene = Rumoca.Simulation.Robotics.SurfaceContactQuery.usePlane(
      minimumReportedGap=-1),
    final initialPosition=standingPose(rig,controlledJoint,standingPosition),
    final integrationStep=physicsStep,
    final commandedDriveTarget=driveRow(rig.joints,controlledJoint,task.target,0),
    final driveStiffness=driveRow(rig.joints,controlledJoint,SonicActuators.stiffness,40),
    final driveDamping=driveRow(rig.joints,controlledJoint,SonicActuators.damping,2),
    final driveLimit=driveRow(rig.joints,controlledJoint,effortLimit,6));
  constant Real physicsStep(unit="s") = 0.005;
  parameter Integer controlledJoint[29] = {1,2,3,6,7,8,9,10,11,12,23,24,25,26,27,28,29,
    40,41,42,43,44,45,46,47,48,49,50,51} "One-based independent joint indices in policy order"
    annotation(Evaluate=true);
  parameter Real standingPosition[29] = {0,0,0,0.3,0.12,0,0.8,0,0,0,0.3,-0.12,0,0.8,0,0,0,
    -0.1311,0.0056,-0.0348,0.2468,-0.1204,-0.0078,-0.1311,-0.0056,0.0348,0.2468,-0.1204,0.0078};
  parameter Real effortLimit[29] = {220,46,118,60,60,24,24,24,6,6,60,60,24,24,24,6,6,
    220,220,220,320,118.2,54.75,220,220,220,320,118.2,54.75};
  parameter Real actionScale[29] = {50/85,0.21,0.525,0.375,0.375,0.2,0.2,0.2,0.075,0.075,
    0.375,0.375,0.2,0.2,0.2,0.075,0.075,0.6875,55/120,0.6875,0.3,118.2/240,54.75/240,
    0.6875,55/120,0.6875,0.3,118.2/240,54.75/240};

  input Real command[3] = zeros(3) "Forward speed, lateral speed, and yaw rate";
  input Real action[29] = zeros(29) "Normalized joint setpoint offsets held across physics steps";
  output Real observation[32] = task.observation;
  output Real reward = task.reward;
  output Real terminal "One when the episode has fallen";
  output Real resetPosition[dofs+1] = initialPosition
    "Pose to commit at episode reset, with zero velocity";
  output Real nextVelocity[dofs] "Semi-implicit step result at time + physicsStep";
  output Real nextPosition[dofs+1] "Position update using the stepped velocity";
protected
  final parameter Integer jointRole[rig.joints] = {sum(if controlledJoint[k]==i then k else 0
    for k in 1:29) for i in 1:rig.joints};
  VelocityTask task(
    command=command,
    rootQuat=position[4:7],
    worldVelocity=velocity[1:3],
    rootAngularVelocity=velocity[4:6],
    jointPosition=position[7 .+ controlledJoint],
    jointVelocity=velocity[6 .+ controlledJoint],
    standingPosition=standingPosition,
    actionScale=actionScale,
    action=action,
    fallen=terminal,
    gaitTime=time);

  function driveRow "Scatter policy quantities into the implicit plant drive order"
    input Integer joints;
    input Integer controlled[29];
    input Real values[29];
    input Real neckValue;
    output Real row[joints];
  algorithm
    row := zeros(joints);
    row[4:5] := fill(neckValue,2);
    for i in 1:29 loop
      row[controlled[i]] := values[i];
    end for;
  end driveRow;

  function standingPose "Set the training posture and align the lowest hull to the floor"
    input Geometry geometry;
    input Integer controlled[29];
    input Real nominal[29];
    output Real pose[geometry.joints+7];
  protected
    Real hingeAngle[geometry.bodies-1];
    Real bodyOrigin[geometry.bodies,3];
    Real bodyOrientation[geometry.bodies,3,3];
    Real minimumGap;
  algorithm
    pose := geometry.initialPosition;
    for i in 1:29 loop
      pose[7+controlled[i]] := nominal[i];
    end for;
    hingeAngle := {geometry.multiplier[i+6]*pose[geometry.coordinate[i+6]+1]+geometry.angleOffset[i]
      for i in 1:geometry.bodies-1};
    (bodyOrigin,bodyOrientation) := Rumoca.MultiBodyLie.Math.revoluteTreePose(geometry.parent,
      geometry.offset,geometry.mount,geometry.axis,hingeAngle,pose[1:3],Quat.to_DCM(Quat.normalize(pose[4:7])));
    (,,,,minimumGap) := Rumoca.Collision.MeshPlane.roundedHullContacts(geometry.selfColliders.vertices,
      geometry.selfColliders.body,geometry.selfColliders.center,geometry.selfColliders.bound,
      geometry.selfColliders.sweep,bodyOrigin,bodyOrientation,{0,0,1},0,0,1,
      packedVertices=geometry.selfColliders.packedVertices,vertexStart=geometry.selfColliders.vertexStart);
    pose[3] := pose[3]-minimumGap+0.001;
  end standingPose;
initial equation
  assert(rig.selfColliders.shapes>0,"Velocity training requires the imported vendor hulls");
  assert(rig.joints>=51 and sum(if jointRole[i]>0 then 1 else 0 for i in 1:rig.joints)==29,
    "The training joint map must select 29 distinct independent joints");
equation
  terminal = noEvent(if position[3]<0.55 or (position[3]<1.05 and bodyRotation[1,3,3]<0.5)
    then 1 else 0);
  nextVelocity = noEvent(if terminal>0.5 then velocity else velocity+physicsStep*acceleration);
  nextPosition = noEvent(if terminal>0.5 then position
    else Integration.floatingPositionStep(position,nextVelocity,physicsStep));

  annotation(Documentation(info="<html><p>The flat-ground scene produces the same
contact inputs consumed by the world-coupled plant. After each evaluation,
commit both next-state ranges together. Keep the policy action fixed for four
5 ms steps per 20 ms evaluation interval. At an episode reset use
<code>resetPosition</code> and zero velocity, then select a new command.</p></html>"));
end VelocityTrainingPlant;
