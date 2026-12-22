within RumPakStd.Worlds.Ocean.Scenarios;
model SeaRayPassenger "Passenger seated on a moving Sea Ray"
  extends SeaRayCruise;
  parameter Real seatFLU[3]={-.8,.52,.84} "Cushion centre in hull metres";
  RumPakStd.Entities.Pedestrian.Rider passenger(appearance=appearance,id=1,offset=seatFLU,
    mount(id=0,meshId=0,nLinks=0,pose(r={boat.east,boat.north,boat.z},
      q=Rumoca.Simulation.Robotics.headingPitchRollToQuat(boat.yaw,-boat.pitch,boat.roll))));
  input RumPakStd.Entities.Pedestrian.Appearance appearance;
  output Integer look[12]=passenger.look;
  output RumPakStd.Entities.Pedestrian.AnimationState animation=passenger.animation;
  Rumoca.Simulation.Systems.Render render(nEntities=1,maxLinks=RumPakStd.Entities.Pedestrian.linkCount);
equation
  connect(passenger.rendered,render.entities[1]);
end SeaRayPassenger;
