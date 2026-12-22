within RumPakStd.Worlds.Outdoor.Farm;
model World "Farm"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    nData=3,
    redeclare function air = wind,
    redeclare function terrain = ground,
    redeclare function surface = ground);
  parameter Real windENU[3](each unit="m/s")=zeros(3) "Uniform ambient wind";
  function wind "The uniform ambient wind"
    extends Rumoca.Simulation.Core.Fields.VectorField;
  algorithm
    v := data[1:3];
  end wind;
  function ground "The McAllister Park bare-earth survey"
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := RumPakStd.Worlds.Outdoor.McAllisterPark.surveyHeight(r[1], r[2]);
  end ground;
equation
  data=windENU;
  annotation(Documentation(info="<html><p>This dry agricultural scene shares the McAllister Park ENU datum and bare-earth survey. Buildings, trees and crops are scenery. The terrain output gives ground elevation.</p></html>"));
end World;
