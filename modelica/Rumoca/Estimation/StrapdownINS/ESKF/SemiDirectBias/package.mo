within Rumoca.Estimation.StrapdownINS.ESKF;

package SemiDirectBias
  "Experimental 15-state semi-direct bias correction geometry"
  annotation(Documentation(info="<html>
<p>The experimental error coordinates couple motion and sensor biases. Pair
<a href=\"modelica://Rumoca.Estimation.StrapdownINS.ESKF.SemiDirectBias.inject\">inject</a>
with
<a href=\"modelica://Rumoca.Estimation.StrapdownINS.ESKF.SemiDirectBias.resetJacobian\">resetJacobian</a>
when moving the 15 by 15 covariance to the corrected state. Keep the cross terms between
motion and biases.</p>
</html>"));
end SemiDirectBias;
