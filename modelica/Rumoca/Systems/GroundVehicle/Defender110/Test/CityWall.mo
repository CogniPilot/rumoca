within Rumoca.Systems.GroundVehicle.Defender110.Test;
model CityWall "Driving at a City block: the curb lifts the front wheels and the block wall stops the body"
  extends Rumoca.Simulation.Scenario(
    redeclare model Environment = Rumoca.Worlds.City.World,
    redeclare model PlatformType = Rumoca.Systems.GroundVehicle.Defender110.System(drive=1,
      initialState=cat(1,{20,0},zeros(19))));
  import Layout = Rumoca.Worlds.City.Layout;
  constant Real tolerance(unit="m") = 1e-9;
  Real nose(unit="m") = system.plant.chassisENU[2] + system.plant.bodyHalfLength "Front of the body, heading north";
equation
  // 20 m east of the junction on the avenue, heading north over its sidewalk toward the north-east block.
  assert(nose <= Layout.frontageOffset + tolerance, "The body never enters the block");
  when time >= 4 then
    assert(abs(nose - Layout.frontageOffset) < tolerance, "Full throttle holds the body against the block wall");
    assert(system.plant.state[4] == 0, "The wall removes the speed that would carry the body into it");
    assert(world.terrain[1] == Layout.roadElevation + Layout.sidewalkRise and world.terrain[2] == Layout.roadElevation + Layout.sidewalkRise,
      "The front wheels stand on the raised sidewalk past the curb");
    assert(world.terrain[3] == Layout.roadElevation and world.terrain[4] == Layout.roadElevation, "The rear wheels are still on the road");
  end when;
  annotation(experiment(StopTime=4.5));
end CityWall;
