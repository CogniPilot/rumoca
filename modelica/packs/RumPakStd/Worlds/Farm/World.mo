within RumPakStd.Worlds.Farm;
model World "Farm"
  extends Rumoca.Simulation.Robotics.LandWorld(
    site=RumPakStd.EarthSites.farm,
    redeclare function terrain = ground,
    collision(final hasTerrainBatch=true),
    redeclare function terrainSamples=heights,
    redeclare function surface = ground);
  function heights
    extends Rumoca.Simulation.Core.Fields.ScalarSamples;
  algorithm
    values:=RumPakStd.Worlds.McAllisterPark.surveyHeights(points);
  end heights;

  function ground "The McAllister Park bare-earth survey"
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := RumPakStd.Worlds.McAllisterPark.surveyHeight(r[1], r[2]);
  end ground;
  annotation(Documentation(info="<html><p>This dry agricultural scene shares the McAllister Park ENU datum and bare-earth survey. Buildings, trees and crops are scenery. The terrain output gives ground elevation.</p>
    <p>Use terrain for wheel contact and windENU for the uniform air field. A host adding a building mesh must also supply its solid to the collision system if it should block a vehicle.</p>
    <p>Example pairing for <a href=\"modelica://Rumoca.Simulation.Robotics.Scenario\">Scenario</a> in the <a href=\"modelica://RumPakStd.Worlds\">worlds guide</a> uses <a href=\"modelica://RumPakStd.Entities.Defender110.System\">Defender110.System</a> as PlatformType.</p></html>"));
end World;
