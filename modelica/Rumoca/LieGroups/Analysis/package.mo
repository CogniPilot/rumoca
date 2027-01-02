within Rumoca.LieGroups;
package Analysis
  "Coordinate-aware functions for Lyapunov, reachability, and contraction analysis"
  annotation(Documentation(info="<html>
<p>Given a relative rotation matrix,
<a href=\"modelica://Rumoca.LieGroups.Analysis.rotationAngle\">rotationAngle</a> returns
its principal angle between zero and &pi; radians. Before interpreting a logarithm,
use
<a href=\"modelica://Rumoca.LieGroups.Analysis.inPrincipalLogDomain\">inPrincipalLogDomain</a>
to check the distance from the ambiguous half-turn. The default margin is 1e-6 rad.</p>
</html>"));
end Analysis;
