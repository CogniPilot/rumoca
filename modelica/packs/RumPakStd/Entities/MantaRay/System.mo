within RumPakStd.Entities.MantaRay;
model System "World-coupled MantaRay"
  extends Rumoca.Simulation.Robotics.SeabedSystem(final nSites=1,
    spawn(positionENU=Plant.homePosition,heading=Modelica.Constants.pi/2-Plant.homeYaw));
  Plant plant(initialPosition=spawn.positionENU,initialYaw=spawn.yawENU,
    currentVelocity=water[1,:],waterLevel=surface[1],bedHeight=terrain[1]);
equation
  sites[1,:]=plant.state[1:3];
  // The plant's attitude is state[7:9], heading counterclockwise from east, nose-up pitch and
  // starboard-down roll: MantaContact.basis is Rz(yaw) Ry(-pitch) Rx(roll), body FLU to ENU, roll port up, the composition headingPitchRollToQuat uses.
  rendered.pose.q=Rumoca.Simulation.Robotics.headingPitchRollToQuat(plant.state[7],plant.state[8],plant.state[9]);
end System;
