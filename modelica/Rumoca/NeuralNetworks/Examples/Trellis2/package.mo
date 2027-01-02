within Rumoca.NeuralNetworks.Examples;
package Trellis2 "Flow sampling examples for TRELLIS.2 image-to-3D inference"
  extends Modelica.Icons.ExamplesPackage;
  annotation(Documentation(info="<html>
<p>Load the Modelica Standard Library for <code>Modelica.Icons.ExamplesPackage</code> before translating the examples.</p>
<p>These equations cover the time schedule and Euler update of a flow sampler. Supply the
velocity predictions separately.
<a href=\"modelica://Rumoca.NeuralNetworks.Examples.Trellis2.SamplerCheck\">SamplerCheck</a>
uses fixed matrices so you can check the arithmetic without a trained network.</p>
</html>"));
end Trellis2;
