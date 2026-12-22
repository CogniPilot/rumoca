// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humanoid.AgibotA3Ultra;
partial model PosePreview "Kinematic inspection of the imported link frames"
  import Quat = Rumoca.LieGroups.SO3.Quat;
  parameter Geometry rig;
  parameter Integer gestureLink(min=2,max=rig.bodies)=7 "Body row whose hinge moves";
  parameter Real excursion(unit="rad")=0.35;
  output Real linkPose[rig.bodies,7];
protected
  Real position[rig.bodies,3];
  Real rotation[rig.bodies,3,3];
  Real angles[rig.bodies-1];
equation
  angles = {rig.multiplier[i+6]*rig.initialPosition[rig.coordinate[i+6]+1]+rig.angleOffset[i]
    + (if i+1 == gestureLink then excursion*sin(2*time) else 0) for i in 1:rig.bodies-1};
  (position,rotation) = Rumoca.MultiBodyLie.Math.revoluteTreePose(
    rig.parent,rig.offset,rig.mount,rig.axis,angles,rig.initialPosition[1:3],
    Quat.to_DCM(Quat.normalize(rig.initialPosition[4:7])));
  for i in 1:rig.bodies loop
    linkPose[i,:] = cat(1,position[i,:],Quat.from_DCM(rotation[i,:,:]));
  end for;
end PosePreview;
