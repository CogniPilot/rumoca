within Rumoca.GeneralRelativity.Metrics;
function minkowski "Flat metric diag(-1, 1, 1, 1) in Cartesian coordinates {ct, x, y, z}"
  extends GeneralRelativity.Interfaces.MetricFunction;
algorithm
  g := [-1.0, 0.0, 0.0, 0.0;
         0.0, 1.0, 0.0, 0.0;
         0.0, 0.0, 1.0, 0.0;
         0.0, 0.0, 0.0, 1.0];
  annotation(Documentation(info="<html>
<p>Use this constant metric as a check before introducing curvature. Coordinates are
{ct,x,y,z} with time multiplied by the speed of light. A displacement {1,1,0,0} in
common length units has zero squared interval because the time and space contributions
cancel.</p>
</html>"));
end minkowski;
