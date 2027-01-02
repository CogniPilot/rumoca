within Rumoca.NeuralNetworks;

function globalAveragePool "Average each channel over all image coordinates"
  input Real x[:,:,:];
  output Real y[size(x,3)];
algorithm
  y := zeros(size(x,3));
  for channel in 1:size(x,3) loop
    for row in 1:size(x,1) loop
      for column in 1:size(x,2) loop
        y[channel] := y[channel] + x[row,column,channel];
      end for;
    end for;
    y[channel] := y[channel]/(size(x,1)*size(x,2));
  end for;
  annotation(Documentation(info="<html>
<p>Reduce the row and column axes of a nonempty image to one mean per channel. A 2 by 2 plane
containing 1, 2, 3 and 4 contributes 2.5 to the output vector. Pass that vector to
<a href=\"modelica://Rumoca.NeuralNetworks.dense\">dense</a> for an image-level
prediction.</p>
</html>"));
end globalAveragePool;
