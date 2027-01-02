within Rumoca.IO.NumPy;
function readReal "Decode a real, integer or boolean NPY array in its stored order"
  import B=Rumoca.IO.Bytes;
  input Integer bytes[:];
  output Real values[:];
protected
  Header h=info(bytes);
  String kind;
  Integer width,p;
  Boolean little,negative;
  Real hi,lo;
algorithm
  (kind,width,little):=encoding(h,size(bytes,1));
  assert(kind<>"U","Expected a numeric NPY array");
  values:=zeros(h.count);
  for i in 1:h.count loop
    p:=h.first+(i-1)*width;
    hi:=B.unsignedValue(bytes,p+(if width==8 and little then 4 else 0),min(width,4),little);
    lo:=if width==8 then B.unsignedValue(bytes,p+(if little then 0 else 4),4,little) else 0;
    negative:=hi>=2.0^(8*min(width,4)-1);
    if kind=="f" then
      values[i]:=if width==4 then B.float32(hi) else B.float64(hi,lo);
    else
      if kind=="i" and negative then hi:=hi-2.0^(8*min(width,4)); end if;
      values[i]:=if width==8 then hi*4294967296.0+lo else hi;
    end if;
  end for;
  annotation(Documentation(info="<html>
<p>Pass the entire NPY byte vector. Values remain in file order, so use
<a href=\"modelica://Rumoca.IO.NumPy.offset\">offset</a> to recover multidimensional indexing.
A Real may round large 64-bit integers. Floating-point input must be finite.</p>
</html>"));
end readReal;
