// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Tests;
model AgibotSensorTests "Verify mounted sensor velocity, acceleration, and pose through a rotating link"
  import Robot = RumPakStd.Entities.AgibotA3Ultra;
  parameter Robot.Geometry rig(bodies=2,joints=1,physicalEntries=1,entries=1,spheres=1,
    parent={0,1},offset={{1,0,0}},mount={identity(3)},axis={{0,0,1}},inertia={identity(6),identity(6)},
    armature={0},damping={0},coordinate=1:7,multiplier=ones(7),angleOffset={0},
    rowStart={1,1,1,1,1,1,1,2},column={7},targetSlot={1},multiplicity={1},
    initialPosition={0,0,0,1,0,0,0,0},sphereBody={2},sphereCentre={{0,0,0}},sphereRadius={.1},
    imuCount=1,imuBody={2},imuOffset={{.5,0,0}},opticalCount=1,opticalBody={2},opticalOffset={{0,.7,.2}});
  Robot.SensorSuite sensors(rig=rig,position=rig.initialPosition,
    velocity={0,0,0,0,0,2,3},acceleration={0,0,0,0,0,1,4},
    bodyPosition={{0,0,0},{1,0,0}},bodyRotation={identity(3),identity(3)});
equation
  assert(max(abs(sensors.imuPose[1,:]-{1.5,0,0,1,0,0,0}))<1e-10,"Incorrect IMU pose");
  assert(max(abs(sensors.imuAngularVelocity[1,:]-{0,0,5}))<1e-10,"Incorrect gyro reading");
  assert(max(abs(sensors.imuLinearVelocity[1,:]-{0,4.5,0}))<1e-10,"Incorrect offset velocity");
  assert(max(abs(sensors.imuSpecificForce[1,:]-{-16.5,3.5,9.80665}))<1e-10,"Incorrect offset acceleration");
  assert(max(abs(sensors.opticalPose[1,:]-{1,.7,.2,1,0,0,0}))<1e-10,"Incorrect optical pose");
end AgibotSensorTests;
