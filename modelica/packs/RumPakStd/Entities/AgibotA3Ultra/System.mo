// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.AgibotA3Ultra;
partial model System "World-coupled AGIBOT A3 Ultra with terrain contact and link poses"
  import Quat = Rumoca.LieGroups.SO3.Quat;
  parameter Boolean useSolidObstacles=false "Sample the flat training floor and world boxes";
  parameter Real floorHeight(unit="m")=0 "Floor under the ECS boxes";
  extends Plant(
    final contactCapacity=rig.spheres,
    final activeContacts=rig.spheres,
    final contactBody=rig.sphereBody,
    final contactNormal=surface.witnesses[:,2:4],
    final contactPoint=solePoint,
    final contactGap=surface.witnesses[:,1],
    windENU=world.air(position[1:3],time,world.data),
    gravity={0,0,-world.g});
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=rig.spheres,
    body=Rumoca.Simulation.Systems.Collision.bodyBounds(bodyPosition,fill(0.08,bodyCount),bodyId));
  extends Rumoca.Simulation.Robotics.Body(rendered(maxLinks=rig.bodies));

protected
  Rumoca.Simulation.Systems.Collision.TerrainQuery groundQuery(
    final nSites=nSites,sites=sites);
  Rumoca.Simulation.Systems.SurfaceContacts surface(
    final nProbes=nSites,final nObstacles=nObstacles+nBodies,
    position=position[1:3],radii=rig.sphereRadius,offsets=arms,
    enclosure=max({sqrt(arms[i,:]*arms[i,:])+rig.sphereRadius[i] for i in 1:nSites}),
    lookAhead=contactMargin,
    terrain=if useSolidObstacles then fill(floorHeight,nSites) else groundQuery.height,
    boxes=cat(1,obstacles,bodies[:,1:7]));
  Real arms[rig.spheres,3];
  Real solePoint[rig.spheres,3] "World-space witnesses on the sole spheres";

equation
  for i in 1:rig.spheres loop
    sites[i,:] = bodyPosition[rig.sphereBody[i],:] +
      bodyRotation[rig.sphereBody[i],:,:]*rig.sphereCentre[i,:];
    arms[i,:] = sites[i,:] - position[1:3];
    solePoint[i,:] = position[1:3] + surface.witnesses[i,5:7];
  end for;
  rendered.pose.r = position[1:3];
  rendered.pose.q = Quat.normalize(position[4:7]);
  rendered.nLinks = bodyCount;
  rendered.linkPose = Rumoca.Simulation.Systems.Render.framePoses(bodyPosition,bodyRotation);

  annotation(Documentation(info="<html><p>Provide vendor geometry, a world instance,
and an effort controller in the concrete scenario. The ECS samples the terrain and boxes under each sole sphere. Rendered link poses
use the imported moving-body order.</p></html>"));
end System;
