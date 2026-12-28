// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation.Robotics;
model TreeSensors "Ideal encoder and IMU readings and sensor poses on the imported rig"
  import Quat = Rumoca.LieGroups.SO3.Quat;
  replaceable record RigData = Rumoca.MultiBodyLie.FloatingTree constrainedby Rumoca.MultiBodyLie.FloatingTree;
  parameter RigData rig;
  input Real position[rig.joints+7];
  input Real velocity[rig.joints+6];
  input Real acceleration[rig.joints+6];
  input Real bodyPosition[rig.bodies,3];
  input Real bodyRotation[rig.bodies,3,3];
  input Real gravity[3](each unit="m/s2") = {0,0,-9.80665};
  output Real jointPosition[rig.bodies-1](each unit="rad") "Encoder angles in vendor hinge order";
  output Real jointVelocity[rig.bodies-1](each unit="rad/s");
  output Real imuPose[rig.imuCount,7] "ENU position followed by the scalar-first IMU-to-world quaternion";
  output Real imuAngularVelocity[rig.imuCount,3](each unit="rad/s") "Gyro channels in mounted IMU axes";
  output Real imuSpecificForce[rig.imuCount,3](each unit="m/s2") "Accelerometer channels in mounted IMU axes";
  output Real imuLinearVelocity[rig.imuCount,3](each unit="m/s") "Velocity at the IMU site, expressed in its axes";
  output Real globalLinearVelocity[rig.imuCount,3](each unit="m/s");
  output Real globalAngularVelocity[rig.imuCount,3](each unit="rad/s");
  output Real upVector[rig.imuCount,3] "Site z axis in world coordinates";
  output Real worldUp[rig.imuCount,3] "World z axis in site coordinates";
  output Real opticalPose[rig.opticalCount,7] "ENU position and scalar-first housing-to-world quaternion";
protected
  Real linear[rig.bodies,3], angular[rig.bodies,3];
  Real linearAcceleration[rig.bodies,3], angularAcceleration[rig.bodies,3];
  Real linkOffset[rig.bodies-1,3], jointAxis[rig.bodies-1,3];
  Real imuLever[rig.imuCount,3], imuRotation[rig.imuCount,3,3];
equation
  linear[1,:] = velocity[1:3];
  linearAcceleration[1,:] = acceleration[1:3];
  angular[1,:] = bodyRotation[1,:,:]*velocity[4:6];
  angularAcceleration[1,:] = bodyRotation[1,:,:]*acceleration[4:6];
  for i in 1:rig.bodies-1 loop
    jointPosition[i] = rig.multiplier[i+6]*position[rig.coordinate[i+6]+1]+rig.angleOffset[i];
    jointVelocity[i] = rig.multiplier[i+6]*velocity[rig.coordinate[i+6]];
    jointAxis[i,:] = bodyRotation[i+1,:,:]*rig.axis[i,:];
    linkOffset[i,:] = bodyPosition[i+1,:]-bodyPosition[rig.parent[i+1],:];
    linear[i+1,:] = linear[rig.parent[i+1],:]+cross(angular[rig.parent[i+1],:],linkOffset[i,:]);
    angular[i+1,:] = angular[rig.parent[i+1],:]+jointAxis[i,:]*jointVelocity[i];
    linearAcceleration[i+1,:] = linearAcceleration[rig.parent[i+1],:]
      +cross(angularAcceleration[rig.parent[i+1],:],linkOffset[i,:])
      +cross(angular[rig.parent[i+1],:],cross(angular[rig.parent[i+1],:],linkOffset[i,:]));
    angularAcceleration[i+1,:] = angularAcceleration[rig.parent[i+1],:]
      +jointAxis[i,:]*(rig.multiplier[i+6]*acceleration[rig.coordinate[i+6]])
      +cross(angular[rig.parent[i+1],:],jointAxis[i,:]*jointVelocity[i]);
  end for;
  for i in 1:rig.imuCount loop
    imuLever[i,:] = bodyRotation[rig.imuBody[i],:,:]*rig.imuOffset[i,:];
    imuRotation[i,:,:] = bodyRotation[rig.imuBody[i],:,:]*Quat.to_DCM(rig.imuQuaternion[i,:]);
    imuPose[i,:] = cat(1,bodyPosition[rig.imuBody[i],:]+imuLever[i,:],Quat.from_DCM(imuRotation[i,:,:]));
    imuAngularVelocity[i,:] = transpose(imuRotation[i,:,:])*angular[rig.imuBody[i],:];
    globalLinearVelocity[i,:] = linear[rig.imuBody[i],:]+cross(angular[rig.imuBody[i],:],imuLever[i,:]);
    globalAngularVelocity[i,:] = angular[rig.imuBody[i],:];
    imuLinearVelocity[i,:] = transpose(imuRotation[i,:,:])*globalLinearVelocity[i,:];
    upVector[i,:] = imuRotation[i,:,3];
    worldUp[i,:] = imuRotation[i,3,:];
    imuSpecificForce[i,:] = transpose(imuRotation[i,:,:])*
      (linearAcceleration[rig.imuBody[i],:]-gravity
       +cross(angularAcceleration[rig.imuBody[i],:],imuLever[i,:])
       +cross(angular[rig.imuBody[i],:],cross(angular[rig.imuBody[i],:],imuLever[i,:])));
  end for;
  for i in 1:rig.opticalCount loop
    opticalPose[i,:] = cat(1,bodyPosition[rig.opticalBody[i],:]+bodyRotation[rig.opticalBody[i],:,:]*rig.opticalOffset[i,:],
      Quat.from_DCM(bodyRotation[rig.opticalBody[i],:,:]*Quat.to_DCM(rig.opticalQuaternion[i,:])));
  end for;

  annotation(Documentation(info="<html><p>The encoder readings include the affine finger couplings.
IMUs report ideal specific force, including gravity and the effect of their offset
from the link origin. The pose and local velocity also match the simulator channels
associated with the MJCF IMU sites. Optical outputs provide housing poses for a
renderer. Imaging and lidar range generation require their own sensor calibration.</p></html>"));
end TreeSensors;
