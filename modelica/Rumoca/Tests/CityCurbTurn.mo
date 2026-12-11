within Rumoca.Tests;
model CityCurbTurn "Reversing and turning across a City curb: the terrain under each wheel is read where the step starts"
  extends Rumoca.Simulation.Scenario(
    redeclare model Environment = Rumoca.Worlds.City.World,
    redeclare model PlatformType = Rumoca.Systems.GroundVehicle.Defender110.System(drive=drive,brake=brake,
      steering=steering,boost=boost,reverseRequest=reverseRequest));
  import Layout = Rumoca.Worlds.City.Layout;
  // The drive of the /sim City runtime check: out of the junction, a turn, a boosted
  // counter-turn, a stop, then reversing while turning, which carries a wheel over a curb.
  Real drive = if time < 3 then .8 elseif time < 5 then .5 elseif time < 6.5 then 1 elseif time < 9.5 then 0 else .5;
  Real brake = if time >= 6.5 and time < 9.5 then 1 else 0;
  Real steering = if time < 3 then 0 elseif time < 5 then .6 elseif time < 6.5 then -.4 elseif time < 9.5 then 0 else .3;
  Real boost = if time >= 5 and time < 6.5 then 1 else 0;
  Real reverseRequest = if time >= 9.5 then 1 else 0;
  Boolean onSidewalk = max(world.terrain) > Layout.roadElevation "Some wheel is on the raised sidewalk";
  Boolean reached(start=false, fixed=true) "Some wheel has reached the sidewalk";
equation
  for k in 1:4 loop
    assert(world.terrain[k] == Layout.elevation(system.sites[k,1], system.sites[k,2]),
      "The world reports the terrain at each site the system gives it");
  end for;
  when onSidewalk then
    reached = true;
  end when;
  when time >= 12.4 then
    assert(reached, "The drive carries a wheel onto the sidewalk");
  end when;
  annotation(experiment(StopTime=12.5));
end CityCurbTurn;
