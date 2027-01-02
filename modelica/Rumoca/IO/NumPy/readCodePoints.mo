within Rumoca.IO.NumPy;
function readCodePoints "Decode fixed-width Unicode strings as rows of Unicode scalar values"
  input Integer bytes[:];
  output Integer values[:,:];
protected
  Header h=info(bytes);
  String kind;
  Integer width,c;
  Boolean little;
  Real scalar;
algorithm
  (kind,width,little):=encoding(h,size(bytes,1));
  assert(kind=="U","Expected a Unicode NPY array");
  values:=fill(0,h.count,div(width,4));
  for i in 1:h.count loop
    for j in 1:div(width,4) loop
      scalar:=Rumoca.IO.Bytes.unsignedValue(bytes,h.first+(i-1)*width+4*(j-1),4,little);
      assert(scalar<=1114111 and (scalar<55296 or scalar>57343),"Invalid Unicode scalar");
      values[i,j]:=integer(scalar);
    end for;
  end for;
  annotation(Documentation(info="<html>
<p>Each output row represents one fixed-width Unicode element. The columns retain the code
point slots including zero padding. Invalid Unicode scalar values raise an assertion. The row
order follows the file.</p>
</html>"));
end readCodePoints;
