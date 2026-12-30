// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.AgibotA3Ultra;
partial model InstrumentedSystem "World-coupled robot with vendor-mounted sensor outputs"
  extends System;
  output Real sensedJointPosition[rig.bodies-1](each unit="rad")=sensors.jointPosition;
  output Real sensedJointVelocity[rig.bodies-1](each unit="rad/s")=sensors.jointVelocity;
  output Real sensedImuPose[rig.imuCount,7]=sensors.imuPose;
  output Real sensedImuAngularVelocity[rig.imuCount,3](each unit="rad/s")=sensors.imuAngularVelocity;
  output Real sensedImuSpecificForce[rig.imuCount,3](each unit="m/s2")=sensors.imuSpecificForce;
  output Real sensedImuLinearVelocity[rig.imuCount,3](each unit="m/s")=sensors.imuLinearVelocity;
  output Real sensedOpticalPose[rig.opticalCount,7]=sensors.opticalPose;
protected
  SensorSuite sensors(rig=rig,position=position,velocity=velocity,acceleration=acceleration,
    bodyPosition=bodyPosition,bodyRotation=bodyRotation,gravity=gravity);
end InstrumentedSystem;
