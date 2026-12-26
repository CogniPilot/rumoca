within RumPakStd.Worlds.Farm;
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
    value := RumPakStd.Worlds.McAllisterPark.surveyHeight(r[1], r[2]);
  end ground;
equation
  data=windENU;
  annotation(Documentation(info="<html><p>This dry agricultural scene shares the McAllister Park ENU datum and bare-earth survey. Buildings, trees and crops are scenery. The terrain output gives ground elevation.</p>
    <p>Use terrain for wheel contact and windENU for the uniform air field. A host adding a building mesh must also supply its solid to the collision system if it should block a vehicle.</p>
    <p>Example pairing for <a href=\"modelica://Rumoca.Simulation.Robotics.Scenario\">Scenario</a> in the <a href=\"modelica://RumPakStd.Worlds\">worlds guide</a> uses <a href=\"modelica://RumPakStd.Entities.Defender110.System\">Defender110.System</a> as PlatformType.</p></html>"));
end World;
