within Rumoca.NeuralNetworks;

function hardSigmoid "Piecewise-linear MobileNet gate"
  input Real x[:];
  output Real y[size(x,1)];
algorithm
  for channel in 1:size(x,1) loop
    y[channel] := if x[channel] <= -3.0 then 0.0
      elseif x[channel] >= 3.0 then 1.0
      else (x[channel]+3.0)/6.0;
  end for;
  annotation(Documentation(info="<html>
<p>Convert a vector of scores into channel weights. The gate rises linearly from zero at −3 to
one at 3 and stays at those limits outside that interval. A score of zero gives half weight in
<a href=\"modelica://Rumoca.NeuralNetworks.scaleChannels\">scaleChannels</a>.</p>
</html>"));
end hardSigmoid;
