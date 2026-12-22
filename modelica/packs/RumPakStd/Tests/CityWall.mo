within RumPakStd.Tests;
model CityWall "Driving at a City block: the curb lifts the front wheels and the block wall stops the body"
  extends Rumoca.Simulation.Robotics.Scenario(
    redeclare model Environment = RumPakStd.Worlds.Outdoor.City.World,
    redeclare model PlatformType = RumPakStd.Entities.GroundVehicle.Defender110.System(drive=1,
      initialState=cat(1,{20,0},zeros(19))));
  import Layout = RumPakStd.Worlds.Outdoor.City.Layout;
  constant Real tolerance(unit="m") = 1e-9;
  Real nose(unit="m") = system.plant.chassisENU[2] + system.plant.bodyHalfLength "Front of the body, heading north";
  Boolean lagging = abs(system.terrain[1] - Layout.elevation(system.plant.wheelsENU[1,1], system.plant.wheelsENU[1,2]))
    > Layout.sidewalkRise/2 "The front left wheel is past the curb before its terrain is";
  Boolean lagged(start=false, fixed=true) "The terrain has followed a wheel over the curb a sample late";
equation
  when lagging then
    lagged = true;
  end when;
  // 20 m east of the junction on the avenue, heading north over its sidewalk toward the north-east block.
  assert(nose <= Layout.frontageOffset + tolerance, "The body never enters the block");
  when time >= 4 then
    assert(abs(nose - Layout.frontageOffset) < tolerance, "Full throttle holds the body against the block wall");
    assert(system.plant.state[4] == 0, "The wall removes the speed that would carry the body into it");
    assert(system.terrain[1] == Layout.roadElevation + Layout.sidewalkRise and system.terrain[2] == Layout.roadElevation + Layout.sidewalkRise,
      "The front wheels stand on the raised sidewalk past the curb");
    assert(system.terrain[3] == Layout.roadElevation and system.terrain[4] == Layout.roadElevation, "The rear wheels are still on the road");
    assert(lagged, "The terrain is read under the previous sample's pose: the front wheel crosses the curb a sample before its terrain rises");
  end when;
  annotation(experiment(StopTime=4.5));
end CityWall;
