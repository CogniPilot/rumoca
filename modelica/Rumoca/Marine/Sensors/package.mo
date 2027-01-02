within Rumoca.Marine;
package Sensors "Marine sensor geometry, measurement noise and echo processing"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>The <a href=\"modelica://Rumoca.Marine.Sensors.DepthSounder\">DepthSounder</a> reads a
fan of ranges followed by four bottom beams from its sensing port. Keep missing echoes
distinct from nearby returns. In particular, a zero range marks no echo and cannot be
interpreted as contact.</p>
</html>"));
end Sensors;
