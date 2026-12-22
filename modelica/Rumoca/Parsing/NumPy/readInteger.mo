within Rumoca.Parsing.NumPy;
function readInteger "Decode integer or boolean data representable as Modelica Integers"
  input Integer bytes[:];
  output Integer values[:];
protected
  Header h=info(bytes);
  String kind=Modelica.Utilities.Strings.substring(h.dtype,2,2);
  Real raw[:]=readReal(bytes);
algorithm
  assert(kind=="i" or kind=="u" or kind=="b","Expected an integer dtype");
  values:=fill(0,h.count);
  for i in 1:h.count loop
    assert(raw[i]>=-Modelica.Constants.Integer_inf-1.0 and raw[i]<=Modelica.Constants.Integer_inf,"Integer element out of range");
    values[i]:=integer(raw[i]);
  end for;
end readInteger;
