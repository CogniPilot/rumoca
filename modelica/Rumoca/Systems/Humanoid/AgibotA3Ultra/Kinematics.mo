// SPDX-License-Identifier: Apache-2.0
within Rumoca.Systems.Humanoid.AgibotA3Ultra;
partial model Kinematics "Body transforms from the independent floating-base coordinates"
  parameter Integer bodies;
  parameter Integer joints;
  parameter Integer parent[bodies] annotation(Evaluate=true);
  parameter Real offset[bodies-1,3];
  parameter Real mount[bodies-1,3,3];
  parameter Real axis[bodies-1,3];
  parameter Integer coordinate[bodies+5] annotation(Evaluate=true);
  parameter Real multiplier[bodies+5];
  parameter Real angleOffset[bodies-1];
  input Real position[joints+7]=cat(1,{0,0,0,1,0,0,0},zeros(joints));
  output Real bodyPosition[bodies,3];
  output Real bodyRotation[bodies,3,3];
protected
  Real jointPosition[bodies-1];
equation
  jointPosition={multiplier[i+6]*position[coordinate[i+6]+1]+angleOffset[i] for i in 1:bodies-1};
  (bodyPosition,bodyRotation)=Rumoca.MultiBodyLie.Math.revoluteTreePose(
    parent,offset,mount,axis,jointPosition,position[1:3],
    Rumoca.LieGroups.SO3.Quat.to_DCM(Rumoca.LieGroups.SO3.Quat.normalize(position[4:7])));
end Kinematics;
