within RumPakStd.Tests;
model CoastalFields "Check the air, seabed and free surface at both Coastal Drive spawns"
  import Coast = RumPakStd.Worlds.CoastalDrive;
  Coast.World world;
  constant Real road[3]={1.5,-34,0};
  constant Real sea[3]={230,0,Coast.Layout.seaLevel};
  Real wind[3]=world.air(road,time,world.data);
  Real current[3]=world.water(sea,time,world.data);
  Real dryDepth=world.surface(road,time,world.data)-world.terrain(road,time,world.data);
  Real waterline=world.surface(sea,time,world.data);
  Real depth=waterline-world.terrain(sea,time,world.data);
equation
  assert(max(abs(wind))+max(abs(current)) < 1e-8,"The default world has no wind or current");
  assert(abs(dryDepth) < 1e-8,"The downtown road must be dry");
  assert(abs(waterline-sea[3]) < 1e-8 and depth > 3,"The open water spawn must be afloat");
  annotation(experiment(StopTime=0.1,Interval=0.01));
end CoastalFields;
