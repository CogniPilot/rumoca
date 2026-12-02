within Robotics.NeuralNetworks;

function relu "Rectified linear activation for a channel-last tensor"
  input Real x[:,:,:];
  output Real y[size(x,1),size(x,2),size(x,3)];
algorithm
  for row in 1:size(x,1) loop
    for column in 1:size(x,2) loop
      for channel in 1:size(x,3) loop
        y[row,column,channel] := if x[row,column,channel] > 0.0
          then x[row,column,channel] else 0.0;
      end for;
    end for;
  end for;
end relu;
