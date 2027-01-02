within Rumoca.IO.NumPy;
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
  annotation(Documentation(info="<html>
<p>Use integer or Boolean arrays. Each value must fit the Modelica Integer range. The result
is a vector in storage order. Use <a href=\"modelica://Rumoca.IO.NumPy.readReal\">readReal</a>
for floating-point input.</p>
</html>"));
end readInteger;
