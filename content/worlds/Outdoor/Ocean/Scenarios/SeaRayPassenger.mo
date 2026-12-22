within Rumoca.Worlds.Ocean.Scenarios;
model SeaRayPassenger "Passenger seated on a moving Sea Ray"
  extends SeaRayCruise;
  parameter Real seatFLU[3]={-.8,.52,.84} "Cushion centre in hull metres";
  Rumoca.Entities.Actors.Rider passenger(appearance=appearance,id=1,offset=seatFLU,
    mount(id=0,meshId=0,nLinks=0,pose(r={boat.east,boat.north,boat.z},
      q=Rumoca.Simulation.Robotics.headingPitchRollToQuat(boat.yaw,-boat.pitch,boat.roll))));
  input Rumoca.Entities.Actors.Appearance appearance;
  output Integer look[12]=passenger.look;
  output Rumoca.Entities.Actors.AnimationState animation=passenger.animation;
  Rumoca.Simulation.Systems.Render render(nEntities=1,maxLinks=Rumoca.Entities.Actors.linkCount);
equation
  connect(passenger.rendered,render.entities[1]);
end SeaRayPassenger;
