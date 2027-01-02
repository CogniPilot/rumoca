within Rumoca.NeuralNetworks;

function softmax "Numerically stable normalized exponential"
  input Real logits[:];
  output Real probability[size(logits,1)];
protected
  Real maximum;
  Real denominator;
algorithm
  assert(size(logits,1) > 0,"softmax requires at least one class");
  maximum := max(logits);
  denominator := 0.0;
  for classIndex in 1:size(logits,1) loop
    probability[classIndex] := exp(logits[classIndex]-maximum);
    denominator := denominator + probability[classIndex];
  end for;
  probability := probability/denominator;
  annotation(Documentation(info="<html>
<p>Pass a nonempty vector of finite class scores. Subtracting the largest score before
exponentiation keeps the largest exponential at one. The output has the same length and sums
to one up to rounding. For example, <code>softmax({1000,1000})</code> gives
<code>{0.5,0.5}</code>.</p>
</html>"));
end softmax;
