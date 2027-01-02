within Rumoca.NeuralNetworks.Examples.Trellis2;
model SamplerCheck "Two-step numerical check without downloading model weights"
  parameter Real latent[2,2] = [1,2;3,4];
  parameter Real conditional[2,2] = [2,3;4,5];
  parameter Real unconditional[2,2] = [1,1;1,1];
  output Real unguided[2,2];
  output Real guided[2,2];
  output Real midpoint;
equation
  midpoint = flowTime(1,2,3);
  unguided = guidedEulerStep(latent,conditional,unconditional,0.5,0.0,7.5,0.7,{0.6,1});
  guided = guidedEulerStep(latent,conditional,unconditional,1.0,0.75,2.0,0.0,{0.6,1});
  assert(abs(midpoint-0.75) < 1e-12, "Incorrect schedule warp");
  assert(abs(unguided[2,2]-1.5) < 1e-12, "Incorrect unconditional-guidance interval handling");
  assert(abs(guided[1,1]-0.25) < 1e-12, "Incorrect guided Euler update");
  annotation(Documentation(info="<html>
<p>Check the default 2 by 2 example at initialization. The warped midpoint is 0.75. The first
guided entry moves from 1 to 0.25 because the velocity is 3 and the time increment is −0.25.
Outside the interval, the last entry moves from 4 to 1.5 using the conditional velocity
alone.</p>
<p>Load the Modelica Standard Library alongside Rumoca before translating this model. The
enclosing package extends <code>Modelica.Icons.ExamplesPackage</code>. The fixed matrices
remove the need for trained network weights.</p>
</html>"));
end SamplerCheck;
