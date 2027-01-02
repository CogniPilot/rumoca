within RumPakStd.Worlds;
package Ocean "Ocean survey with a sailboat, submarine and aircraft"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>The <a href=\"modelica://RumPakStd.Worlds.Ocean.World\">World</a> supplies wind and
water around a focus point. A vessel belongs in the surrounding composition. Start
with <a href=\"modelica://RumPakStd.Worlds.Ocean.Scenarios\">Scenarios</a> for examples
of boats sharing the same fields.</p>
<p>For a point measurement,
<a href=\"modelica://RumPakStd.Worlds.Ocean.SurfaceProbe\">SurfaceProbe</a> expects a
surrounding <code>FleetWater</code> instance. For a fixed mesh and prescribed current,
see <a href=\"modelica://RumPakStd.Worlds.Ocean.ShipwreckFlow\">ShipwreckFlow</a>.</p>
</html>"));
end Ocean;
