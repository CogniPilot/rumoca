within Rumoca.Marine;
package Harbor "Surveyed harbor seabed, port lift and harbor navigation shared by the sailing, wreck and powerboat models"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>For a local bed height, use
<a href=\"modelica://Rumoca.Marine.Harbor.Bathymetry.plane\">plane</a> with east and
north coordinates in metres. It returns the bed elevation and an upward normal.
Compare the elevation with a water level in the same vertical datum to obtain depth.</p>
</html>"));
end Harbor;
