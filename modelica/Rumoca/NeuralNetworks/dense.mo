within Rumoca.NeuralNetworks;

function dense "Affine fully connected layer"
  input Real x[:];
  input Real weight[:,size(x,1)] "Output channel by input channel";
  input Real bias[size(weight,1)] = zeros(size(weight,1));
  output Real y[size(weight,1)];
algorithm
  y := bias + weight*x;
  annotation(Documentation(info="<html>
<p>Each row of <code>weight</code> defines one output. The optional bias defaults to zero.
With two inputs, <code>dense({1,2}, [1,0; 0,1; 1,1])</code> returns <code>{1,2,3}</code>. Feed
these scores to <a href=\"modelica://Rumoca.NeuralNetworks.softmax\">softmax</a> to obtain
class probabilities.</p>
</html>"));
end dense;
