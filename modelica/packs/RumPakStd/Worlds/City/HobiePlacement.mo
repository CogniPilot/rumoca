within RumPakStd.Worlds.City;
model HobiePlacement "Place a passive catamaran on the City road"
  parameter Real startEast(unit="m")=0;
  parameter Real startNorth(unit="m")=-7;
  parameter Real heading(unit="rad")=0;
  inner World world;
  RumPakStd.Entities.Hobie16.Grounded system(
    meshId=1,
    p_start={startEast,startNorth,1.5},
    q_start=Rumoca.Simulation.Robotics.headingPitchRollToQuat(heading,0,0));
  Rumoca.Simulation.Systems.Render render(nEntities=1,maxLinks=2);
  output Real placementBox[7]=system.placementBox "Collision box published to ground traffic";
equation
  connect(system.rendered,render.entities[1]);
  annotation(experiment(StopTime=3,Interval=0.02),
    __Rumoca_Render(meshes={"modelica://RumPakStd.Entities.Hobie16/Resources/Visualization/hobie-rigged.glb"}));
end HobiePlacement;
