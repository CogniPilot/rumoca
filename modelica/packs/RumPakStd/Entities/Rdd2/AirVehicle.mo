within RumPakStd.Entities.Rdd2;

// SPDX-License-Identifier: Apache-2.0

partial model AirVehicle "Common body and four moving rotor links"
  extends Rumoca.Simulation.Robotics.AirTerrainSystem(final nSites=1, final linkCount=4);
  parameter Real hubs[4,3] "Hub offsets from the centre of mass, body FLU";
  Real supportHeight(unit="m") = if nObstacles > 0 then
    Rumoca.Collision.yawBoxSupportHeight(sites[1,:], terrain[1], obstacles) else terrain[1];
  Real bladeAngle[4](each unit="rad") "Unwrapped azimuth about each hub's up axis";
equation
  for i in 1:linkCount loop
    rendered.linkPose[i,:]=cat(1,
      rendered.pose.r+Rumoca.LieGroups.SO3.Quat.rotate(rendered.pose.q,hubs[i,:]),
      Rumoca.LieGroups.SO3.Quat.product(rendered.pose.q,
        {cos(bladeAngle[i]/2),0,0,sin(bladeAngle[i]/2)}));
  end for;
end AirVehicle;
