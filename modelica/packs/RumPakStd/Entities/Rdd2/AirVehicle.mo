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
  output Real probeBottom[Airframe.probeCount,3](each unit="m")=
    {surface.centres[i,:]-{0,0,Airframe.radii[i]} for i in 1:Airframe.probeCount}
    "Bottom of each rotated sphere in ENU for sampling the local water surface";
  output Real velocity[3](each unit="m/s") "Centre of mass velocity in ENU";
  output Boolean hardImpact = max({if surface.gap[i] <= 0.025 then
    (surface.supportVelocity[i,:]-velocity-cross(angularVelocity,surface.witnesses[i,5:7]))*
      surface.witnesses[i,2:4] else 0.0
    for i in 1:Airframe.probeCount}) > 2.5
    "Closing speed at a skid, arm or body contact exceeds normal landing speed";
  output Real bladeAngle[4](each unit="rad") "Unwrapped azimuth about each hub's up axis";
  output Real probeTrace[Airframe.probeCount,3,3](each unit="m")
    "Sphere centre, sphere contact point and support witness in body FLU";
  output Real clearanceMM[Airframe.probeCount]=1000*surface.gap
    "Signed gap to the selected contact surface in millimetres";
protected
  Real angularVelocity[3](each unit="rad/s") "Body rotation rate in ENU";
  Real rotation[3,3]=Rumoca.LieGroups.SO3.Quat.to_DCM(rendered.pose.q);
  Rumoca.Simulation.Systems.SurfaceProbes surface(final nProbes=Airframe.probeCount,
    final nObstacles=nObstacles+nBodies,bodyId=bodyId,radii=Airframe.radii,
    boxes=cat(1,obstacles,bodies[:,1:7]),position=sites[1,:],
    centres={sites[1,:]+rotation*probes[i,:] for i in 1:Airframe.probeCount});
equation
  for i in 1:Airframe.probeCount loop
    probeTrace[i,1,:]=probes[i,:];
    probeTrace[i,2,:]=transpose(rotation)*surface.witnesses[i,5:7];
    probeTrace[i,3,:]=probeTrace[i,2,:]-surface.gap[i]*(transpose(rotation)*surface.witnesses[i,2:4]);
  end for;
  for i in 1:linkCount loop
    rendered.linkPose[i,:]=cat(1,
      rendered.pose.r+Rumoca.LieGroups.SO3.Quat.rotate(rendered.pose.q,hubs[i,:]),
      Rumoca.LieGroups.SO3.Quat.product(rendered.pose.q,
        {cos(bladeAngle[i]/2),0,0,sin(bladeAngle[i]/2)}));
  end for;
end AirVehicle;
