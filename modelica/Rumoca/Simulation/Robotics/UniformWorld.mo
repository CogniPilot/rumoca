within Rumoca.Simulation.Robotics;
model UniformWorld "Spatially uniform Earth-like world for controlled experiments"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    nData=9,
    redeclare function air = wind,
    redeclare function water = uniformWater,
    redeclare function terrain = floor,
    redeclare function surface = level,
    redeclare function surfaceSamples = levels);
  parameter Real currentENU[3](each unit="m/s")=zeros(3);
  parameter Real floorHeight(unit="m")=0,waterHeight(unit="m")=floorHeight;
  function wind "The uniform wind"
    extends Rumoca.Simulation.Core.Fields.VectorField;
  algorithm
    v := data[1:3];
  end wind;
  function floor "The floor height"
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := data[7];
  end floor;
  function levels "Uniform water level at every site"
    extends Rumoca.Simulation.Core.Fields.ScalarSamples;
  algorithm
    values:=fill(level(zeros(3),t,data),size(points,1));
  end levels;
  function level "The water level, or the floor where dry"
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := data[8];
  end level;
  function uniformWater "The current, where the world has water; a named stop where it is dry"
    extends Rumoca.Simulation.Core.Fields.VectorField;
  algorithm
    assert(data[9] > 0.5, "this world provides no water field (its water height is at or below its floor)");
    v := data[4:6];
  end uniformWater;
equation
  data = cat(1, weatherWind, currentENU, {floorHeight, max(floorHeight, waterHeight), if waterHeight > floorHeight then 1 else 0});
end UniformWorld;
