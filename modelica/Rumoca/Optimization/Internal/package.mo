within Rumoca.Optimization;
package Internal "Projections and residuals used by the QP solvers"
  annotation(Documentation(info="<html>
<p>A sweep updates coordinates or contact blocks in sequence. The residual routines
assess the returned candidate without performing another sweep. Use
<a href=\"modelica://Rumoca.Optimization.boxQP\">boxQP</a> or
<a href=\"modelica://Rumoca.Optimization.frictionConeQP\">frictionConeQP</a> to apply
the stopping criterion and report the active set.</p>
</html>"));
end Internal;
