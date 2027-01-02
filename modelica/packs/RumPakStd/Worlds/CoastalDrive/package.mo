within RumPakStd.Worlds;
package CoastalDrive "An original downtown, hillside highway, suburb and beach"
  extends Modelica.Icons.Package;
  annotation(uses(Rumoca),
    Documentation(info="<html>
<p>Follow <a href=\"modelica://RumPakStd.Worlds.CoastalDrive.Drive\">Drive</a> from its
starting position at 1.5 m east and 34 m south of the origin. It exposes the two
traffic signals in addition to the vehicle state.</p>
<p>In <a href=\"modelica://RumPakStd.Worlds.CoastalDrive.World\">World</a>, subtract ground
elevation from the surface height to obtain water depth. The surface follows the
terrain on dry land, so this difference is zero there.</p>
</html>"));
end CoastalDrive;
