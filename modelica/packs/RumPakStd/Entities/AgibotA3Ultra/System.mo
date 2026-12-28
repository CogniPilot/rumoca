// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.AgibotA3Ultra;
partial model System "World-coupled AGIBOT A3 Ultra with terrain contact and link poses"
  import Quat = Rumoca.LieGroups.SO3.Quat;
  parameter Boolean useSolidObstacles=false
    "Use the ECS boxes above a flat floor instead of a terrain height field" annotation(Evaluate=true);
  parameter Real floorHeight(unit="m")=0 "Floor under the ECS boxes";
  extends Plant(
    final contactCapacity=rig.spheres,
    final activeContacts=rig.spheres,
    final contactBody=rig.sphereBody,
    final contactNormal=soleNormal,
    final contactPoint=solePoint,
    final contactGap=soleGap,
    windENU=world.air(position[1:3],time,worldData),
    gravity={0,0,-world.g});
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=rig.spheres);
  extends Rumoca.Simulation.Robotics.Body(rendered(maxLinks=rig.bodies));

protected
  Real solePoint[rig.spheres,3] "World-space contact points on the sole spheres";
  Real soleNormal[rig.spheres,3];
  Real soleGap[rig.spheres];
  Rumoca.Simulation.Systems.SurfaceContacts surfaces(
    final nProbes=rig.spheres,final nObstacles=nObstacles,final margin=contactMargin,
    position=position[1:3],offsets={sites[i,:]-position[1:3] for i in 1:rig.spheres},
    radii=rig.sphereRadius,terrain=fill(floorHeight,rig.spheres),boxes=obstacles,
    enclosure=max({sum(abs(sites[i,:]-position[1:3]))+rig.sphereRadius[i] for i in 1:rig.spheres}))
    if useSolidObstacles;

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
    if useSolidObstacles then
      soleGap[i] = surfaces.witnesses[i,1];
      soleNormal[i,:] = surfaces.witnesses[i,2:4];
      solePoint[i,:] = position[1:3]+surfaces.witnesses[i,5:7];
    else
      soleNormal[i,:] = {0,0,1};
      solePoint[i,:] = sites[i,:]-{0,0,rig.sphereRadius[i]};
      soleGap[i] = solePoint[i,3]-world.terrain(solePoint[i,:],time,worldData);
    end if;
  end for;
  rendered.pose.r = position[1:3];
  rendered.pose.q = Quat.normalize(position[4:7]);
  rendered.nLinks = bodyCount;
  rendered.linkPose = framePoses(bodyPosition,bodyRotation);

  annotation(Documentation(info="<html><p>Provide vendor geometry, a world instance,
and an effort controller in the concrete scenario. Terrain queries use the
individual sole spheres and an up-facing contact normal. With useSolidObstacles,
the ECS finds the deepest contact for each sphere against a flat floor and
the world's box faces, edges and corners. Rendered link poses
use the imported moving-body order.</p></html>"));
end System;
