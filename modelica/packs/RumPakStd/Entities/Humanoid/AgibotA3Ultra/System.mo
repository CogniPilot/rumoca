// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humanoid.AgibotA3Ultra;
partial model System "World-coupled AGIBOT A3 Ultra with terrain contact and link poses"
  import Quat = Rumoca.LieGroups.SO3.Quat;
  extends Plant(
    final contactCapacity=rig.spheres,
    final activeContacts=rig.spheres,
    final contactBody=rig.sphereBody,
    final contactNormal=fill({0,0,1},rig.spheres),
    final contactPoint=solePoint,
    final contactGap={solePoint[i,3]-world.terrain(solePoint[i,:],time,worldData) for i in 1:rig.spheres},
    windENU=world.air(position[1:3],time,worldData),
    gravity={0,0,-world.g});
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=rig.spheres);
  extends Rumoca.Simulation.Robotics.Body(rendered(maxLinks=rig.bodies));

protected
  Real solePoint[rig.spheres,3] "World-space bottoms of the collision spheres";

  function framePoses "Convert the body frame arrays to the rendered pose layout"
    input Real bodyPosition[:,3];
    input Real bodyRotation[size(bodyPosition,1),3,3];
    output Real linkPose[size(bodyPosition,1),7];
  algorithm
    linkPose := zeros(size(bodyPosition,1),7);
    for i in 1:size(bodyPosition,1) loop
      linkPose[i,:] := cat(1,bodyPosition[i,:],Quat.from_DCM(bodyRotation[i,:,:]));
    end for;
    annotation(Inline=false);
  end framePoses;

equation
  for i in 1:rig.spheres loop
    sites[i,:] = bodyPosition[rig.sphereBody[i],:] +
      bodyRotation[rig.sphereBody[i],:,:]*rig.sphereCentre[i,:];
    solePoint[i,:] = sites[i,:] - {0,0,rig.sphereRadius[i]};
  end for;
  rendered.pose.r = position[1:3];
  rendered.pose.q = Quat.normalize(position[4:7]);
  rendered.nLinks = bodyCount;
  rendered.linkPose = framePoses(bodyPosition,bodyRotation);

  annotation(Documentation(info="<html><p>Provide vendor geometry, a world instance,
and an effort controller in the concrete scenario. Terrain queries use the
individual sole spheres and an up-facing contact normal. Rendered link poses
use the imported moving-body order.</p></html>"));
end System;
