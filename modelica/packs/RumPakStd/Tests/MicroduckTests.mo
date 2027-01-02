within RumPakStd.Tests;
package MicroduckTests "MicroDuck tree kinematics and independent jaw mechanics"
  model InitialPose "The start height computed from the rest tree puts the lowest sole sphere 1 mm above the ground"
    Entities.Microduck.Robot robot;
    Real soleCorner[2,4,3](each unit="m") "Sole contact-sphere centres, world";
    Real lowest(unit="m") "Lowest sole-sphere bottom";
  protected
    Real halfLength=robot.footLength/2;
    Real halfWidth=robot.footWidth/2;
  equation
    for x in 1:2 loop
      for y in 1:2 loop
        soleCorner[1,2*(x-1)+y,:]=robot.leftSole.frame_b.r_0+transpose(robot.leftSole.frame_b.R.T)
          *{(2*x-3)*halfLength,(2*y-3)*halfWidth,0};
        soleCorner[2,2*(x-1)+y,:]=robot.rightSole.frame_b.r_0+transpose(robot.rightSole.frame_b.R.T)
          *{(2*x-3)*halfLength,(2*y-3)*halfWidth,0};
      end for;
    end for;
    lowest=min(soleCorner[:,:,3])-robot.leftSoleContact.radius[1];
    // Mechanics.restTree and the MultiBodyLie joints and mounts compute the same forward kinematics.
    assert(not initial() or abs(lowest-0.001)<1e-9,"Start height does not place the soles 1 mm above the ground");
  end InitialPose;

  model ArticulatedBeak "An open jaw carries lower-beak loads through its own hinge"
    import A = RumPakStd.Entities.Microduck.ArticulatedMechanics;
    parameter A.Geometry rig = A.geometry();
    parameter Real closed[A.positions] = cat(1, {0,0,0.5,1,0,0,0}, A.home);
    parameter Real opened[A.positions] = closed + {if i == 7 + A.jawJoint then 0.30 else 0 for i in 1:22};
    parameter Real action[A.hinges] = {if i == A.jawJoint then 1 else 0 for i in 1:15};
    parameter Real policy[A.hinges] = {if i == A.jawJoint or i == 3 then -2 else A.home[i] for i in 1:15};
    Real closedPosition[A.bodies,3];
    Real closedRotation[A.bodies,3,3];
    Real openPosition[A.bodies,3];
    Real openRotation[A.bodies,3,3];
    Real openAxes[A.hinges,3];
    Real upperClosed[3];
    Real lowerClosed[3];
    Real upperOpen[3];
    Real lowerOpen[3];
    Real push[3];
    Real lowerEffort[A.dofs];
    Real upperEffort[A.dofs];
    Real target[A.hinges];
    Real motorTorque[A.hinges];
    Real torque[A.hinges];
    Real stopDamping[A.hinges];
  equation
    (closedPosition,closedRotation,) = A.pose(rig,closed);
    (openPosition,openRotation,openAxes) = A.pose(rig,opened);
    (upperClosed,lowerClosed) = A.beakPoints(rig,closedPosition,closedRotation);
    (upperOpen,lowerOpen) = A.beakPoints(rig,openPosition,openRotation);
    push = cross(openAxes[A.jawJoint,:], lowerOpen - openPosition[A.jawBody,:]);
    lowerEffort = A.pointWrench(A.jawBody,openPosition,openRotation,openAxes,lowerOpen,push);
    upperEffort = A.pointWrench(A.headBody,openPosition,openRotation,openAxes,upperOpen,push);
    (target,motorTorque,torque,stopDamping) = A.servoEffort(rig.armature,
      opened[8:A.positions] + {if i == A.jawJoint then 0.35 else 0 for i in 1:15},
      zeros(A.hinges),action,true,policy);
    assert(max(abs(upperOpen - upperClosed)) < 1e-12 and sqrt((lowerOpen - lowerClosed)*(lowerOpen - lowerClosed)) > 0.008,
      "Opening the servo must move the lower jaw without moving the head frame");
    assert(abs(lowerEffort[6 + A.jawJoint] - push*push) < 1e-12 and upperEffort[6 + A.jawJoint] == 0,
      "Only the lower-beak load should apply a generalized torque to the jaw hinge");
    assert(target[3] == -2 and abs(target[A.jawJoint] - 0.6108652381980153) < 1e-12,
      "Native policy targets bypass the command clamp, while the jaw uses its own normalized control");
    assert(torque[A.jawJoint] < motorTorque[A.jawJoint] - 3 and stopDamping[A.jawJoint] > 0.9,
      "The mechanical end stop must oppose overtravel without overwriting servo torque");
    assert(A.viewerBody[15] == 16 and max(abs(rig.mountRotation[15,:,:] - [0,1,0;1,0,0;0,0,-1])) < 1e-12,
      "The authored right ankle rotation must be retained in the last viewer body");
  end ArticulatedBeak;

  model PositionActuator "With positionActuators the composed servos apply the articulated plant's MJCF position law"
    import A = RumPakStd.Entities.Microduck.ArticulatedMechanics;
    constant Real offset[15] = {.2,-.15,.3,-.4,.25,-.1,.35,-.3,.12,0,-.2,.15,-.3,.4,-.25}
      "Targets off home within the linear range of the 0.96 N.m limit";
    Entities.Microduck.Robot robot(positionActuators=true, usePolicyPosition=true, policyPosition=A.home + offset);
    Real target[15], motorTorque[15], effort[15], damping[15];
  equation
    (target, motorTorque, effort, damping) = A.servoEffort(fill(robot.jawServo.armature, 15), A.home, zeros(15),
      zeros(15), true, A.home + offset);
    assert(not initial() or max({(if i == A.jawJoint then 0 else 1)*abs(robot.motorTorque[i] - motorTorque[i]) for i in 1:15}) < 1e-12,
      "the composed MJCF servo torque matches the articulated plant's at the start pose");
    assert(not initial() or abs(robot.leftKnee.armature - .0018) < 1e-15 and abs(robot.leftKnee.damping - .053) < 1e-15
      and abs(robot.leftKnee.friction - .0048) < 1e-15, "the MJCF passive coefficients replace the identified ones");
    assert(not initial() or (robot.terminalVoltage == 0 and robot.stateOfCharge == 0 and max(abs(robot.estimatedCurrent)) == 0),
      "electrical telemetry reads zero");
  end PositionActuator;

  model StandingBalance "Unassisted start on level ground with the electric servos"
    Entities.Microduck.Stand robot;
  equation
    assert(noEvent(robot.trunk.r_0[3] > 0.11 and robot.bodyRotation[1,3,3] > 0.98),
      "MicroDuck must support its weight and keep its trunk upright");
    annotation(experiment(StopTime=4, Interval=0.002, Tolerance=1e-6));
  end StandingBalance;
  annotation(Documentation(info="<html>
<p><code>InitialPose</code> checks the height derived from the rest geometry.
<code>ArticulatedBeak</code> checks that the open lower beak transfers loads through its own
hinge.</p>
</html>"));
end MicroduckTests;
