within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

partial model AirVehicle "Common body and four moving rotor links"
  extends Rumoca.Simulation.Robotics.AirTerrainSystem(final nSites=1, final linkCount=4,
    body=surface.body);
  parameter Real hubs[4,3] "Hub offsets from the centre of mass, body FLU";
  final parameter Real probes[Airframe.probeCount,3]=Airframe.probes(hubs);
  final parameter Real inertia[6,6]=diagonal(cat(1,Airframe.inertia,fill(Airframe.mass,3)));
  // The altimeter sees the highest support below the centre. Each skid
  // and arm has a separate witness, including contacts with vertical faces.
  output Real supportHeight(unit="m") = if nObstacles > 0 then
    Rumoca.Collision.yawBoxSupportHeight(sites[1,:], terrain[1], obstacles) else terrain[1];
  output Real bladeAngle[4](each unit="rad") "Unwrapped azimuth about each hub's up axis";
protected
  Real rotation[3,3]=Rumoca.LieGroups.SO3.Quat.to_DCM(rendered.pose.q);
  Rumoca.Simulation.Systems.SurfaceProbes surface(final nProbes=Airframe.probeCount,
    final nObstacles=nObstacles+nBodies,bodyId=bodyId,radii=Airframe.radii,
    boxes=cat(1,obstacles,bodies[:,1:7]),position=sites[1,:],
    centres={sites[1,:]+rotation*probes[i,:] for i in 1:Airframe.probeCount});
equation
  for i in 1:linkCount loop
    rendered.linkPose[i,:]=cat(1,
      rendered.pose.r+Rumoca.LieGroups.SO3.Quat.rotate(rendered.pose.q,hubs[i,:]),
      Rumoca.LieGroups.SO3.Quat.product(rendered.pose.q,
        {cos(bladeAngle[i]/2),0,0,sin(bladeAngle[i]/2)}));
  end for;
end AirVehicle;
