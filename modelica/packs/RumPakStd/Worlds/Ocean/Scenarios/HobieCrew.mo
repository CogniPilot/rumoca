within RumPakStd.Worlds.Ocean.Scenarios;
model HobieCrew "Hobie 16 crew following the ballast position and leaning outboard"
  extends HobieRace(nVehicles=2,render(maxLinks=RumPakStd.Entities.Actor.linkCount),
    boat(rendered(maxLinks=RumPakStd.Entities.Actor.linkCount)));
  Real seatFLU[3]={boat.ballastX,boat.ballastY,boat.ballastZ-.28};
  Real facing=if boat.ballastY>=0 then -Modelica.Constants.pi/2 else Modelica.Constants.pi/2;
  RumPakStd.Entities.Actor.Rider crew(appearance=appearance,id=nextId,meshId=9,
    mount(maxLinks=RumPakStd.Entities.Actor.linkCount),hike=min(1,abs(boat.ballastY)/boat.ballastTrapezeReach),
    mountPosition=seatFLU,mountAttitude={cos(facing/2),0,0,sin(facing/2)});
  parameter RumPakStd.Entities.Actor.Appearance appearance;
  output Integer look[12]=crew.look;
  output RumPakStd.Entities.Actor.AnimationState animation=crew.animation;
equation
  connect(boat.rendered,crew.mount);
  connect(crew.rendered,render.entities[2]);
end HobieCrew;
