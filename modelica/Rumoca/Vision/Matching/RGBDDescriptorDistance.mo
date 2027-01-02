within Rumoca.Vision.Matching;
function RGBDDescriptorDistance "Squared Euclidean distance between descriptors"
  input Real first[:];
  input Real second[size(first,1)];
  output Real distance;
protected
  Real delta;
algorithm
  distance := 0.0;
  for k in 1:size(first,1) loop
    delta := first[k]-second[k];
    distance := distance+delta*delta;
  end for;
  annotation(Documentation(info="<html>
<p>Supply equal-length descriptor vectors. The result is the sum of squared differences, so a
distance threshold in Euclidean units must be squared first. For {0,0} and {3,4} the result is
25.</p>
</html>"));
end RGBDDescriptorDistance;
