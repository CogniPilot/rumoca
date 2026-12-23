within RumPakStd.Worlds.City;
model World "A downtown junction with two-way streets and marked crossings"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    nData=3,
    redeclare function air = wind,
    redeclare function terrain = ground,
    redeclare function surface = ground,
    final nObstacles=4,
    final obstacles=RumPakStd.Worlds.City.Layout.blocks);
  parameter Real windENU[3](each unit="m/s")={2.5,3.5,0} "Mean ambient wind";
  function wind "Ambient wind with a slow gust"
    extends Rumoca.Simulation.Core.Fields.VectorField;
  algorithm
    v := (1+0.18*sin(1.7*t)+0.08*sin(3.9*t))*data[1:3];
  end wind;
  RumPakStd.Systems.TrafficLights signals "Traffic signals for the central junction";
  function ground "The road, and the sidewalks and blocks raised by the curb height"
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := Layout.elevation(r[1], r[2]);
  end ground;
equation
  data=windENU;
  annotation(Documentation(info="<html><p>The origin is the center of the junction. The world supplies dry ground: the road, and the sidewalks and blocks raised by the curb height beyond each curb line. The four blocks behind the building frontage are solid boxes for collision.</p></html>"));
end World;
