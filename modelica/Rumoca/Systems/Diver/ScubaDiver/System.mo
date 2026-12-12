within Rumoca.Systems.Diver.ScubaDiver;
model System "World-coupled ScubaDiver"
  extends Rumoca.Simulation.PartialSystem(final nSites=1);
  extends Rumoca.Simulation.Interfaces.Entity;
  Plant plant(currentVelocity=water[1,:],waterLevel=surface[1],bedHeight=terrain[1]);
equation
  sites[1,:]=plant.state[1:3];
  // The plant's attitude is state[7:9], heading counterclockwise from east, nose-up pitch and
  // starboard-down roll: its basis is Rz(heading) Ry(-pitch) Rx(roll) with columns forward, port and dorsal, the composition headingPitchRollToQuat uses.
  rendered.pose.r=plant.state[1:3];
  rendered.pose.q=Rumoca.Simulation.Interfaces.headingPitchRollToQuat(plant.state[7],plant.state[8],plant.state[9]);
  rendered.nLinks=0;
end System;
