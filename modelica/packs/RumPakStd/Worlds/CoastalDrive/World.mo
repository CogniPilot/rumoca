within RumPakStd.Worlds.CoastalDrive;
model World "Coastal ground with a persistent downtown collision footprint"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    redeclare function air=Rumoca.Simulation.Core.Fields.Still,
    redeclare function water=Rumoca.Simulation.Core.Fields.Still,
    redeclare function terrain=ground,
    redeclare function surface=waterline,
    final nObstacles=4,
    final obstacles=RumPakStd.Worlds.City.Layout.blocks);
  RumPakStd.Systems.TrafficLights signals "Traffic signals for the downtown junction";
  function ground
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := Layout.elevation(r[1],r[2]);
  end ground;

  function waterline "Mean water height, clipped to the shore on land"
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := max(Layout.seaLevel, Layout.elevation(r[1],r[2]));
  end waterline;
  annotation(Documentation(info="<html><p>Terrain follows Layout.elevation. Air and water are at rest. The water column extends from the seabed to Layout.seaLevel and has zero depth on dry land. The four obstacle boxes come from the City layout.</p>
    <p>Example pairing for <a href=\"modelica://Rumoca.Simulation.Robotics.Scenario\">Scenario</a> in the <a href=\"modelica://RumPakStd.Worlds\">worlds guide</a> uses <a href=\"modelica://RumPakStd.Entities.Defender110.System\">Defender110.System</a> as PlatformType.</p></html>"));
end World;
