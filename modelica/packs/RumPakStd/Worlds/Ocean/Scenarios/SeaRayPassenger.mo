within RumPakStd.Worlds.Ocean.Scenarios;
model SeaRayPassenger "Passenger seated on a moving Sea Ray"
  extends SeaRayCruise(nVehicles=2,render(maxLinks=RumPakStd.Entities.Actor.linkCount),
    boat(rendered(maxLinks=RumPakStd.Entities.Actor.linkCount)));
  parameter Real seatFLU[3]={-.8,.52,.84} "Cushion centre in hull metres";
  RumPakStd.Entities.Actor.Rider passenger(appearance=appearance,id=nextId,meshId=9,
    mount(maxLinks=RumPakStd.Entities.Actor.linkCount),offset=seatFLU);
  parameter RumPakStd.Entities.Actor.Appearance appearance;
  output Integer look[12]=passenger.look;
  output RumPakStd.Entities.Actor.AnimationState animation=passenger.animation;
equation
  connect(boat.rendered,passenger.mount);
  connect(passenger.rendered,render.entities[2]);
end SeaRayPassenger;
