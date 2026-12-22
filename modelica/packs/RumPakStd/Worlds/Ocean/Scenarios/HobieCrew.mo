within RumPakStd.Worlds.Ocean.Scenarios;
model HobieCrew "Hobie 16 crew following the ballast position and leaning outboard"
  extends HobieRace;
  Real hullQ[4]=Rumoca.Simulation.Robotics.headingPitchRollToQuat(boat.heading,-boat.pitch,boat.heel);
  Real seatFLU[3]={boat.ballastX,boat.ballastY,boat.ballastZ-.28};
  Real facing=if boat.ballastY>=0 then -Modelica.Constants.pi/2 else Modelica.Constants.pi/2;
  RumPakStd.Entities.Pedestrian.Rider crew(appearance=appearance,id=1,hike=min(1,abs(boat.ballastY)/boat.ballastTrapezeReach),
    mount(id=0,meshId=0,nLinks=0,pose(
      r={boat.east,boat.north,boat.heave}+Rumoca.LieGroups.SO3.Quat.rotate(hullQ,seatFLU),
      q=Rumoca.LieGroups.SO3.Quat.product(hullQ,{cos(facing/2),0,0,sin(facing/2)}))));
  input RumPakStd.Entities.Pedestrian.Appearance appearance;
  output Integer look[12]=crew.look;
  output RumPakStd.Entities.Pedestrian.AnimationState animation=crew.animation;
  Rumoca.Simulation.Systems.Render render(nEntities=1,maxLinks=RumPakStd.Entities.Pedestrian.linkCount);
equation
  connect(crew.rendered,render.entities[1]);
end HobieCrew;
