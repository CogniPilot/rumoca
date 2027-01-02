within Rumoca.IO.NumPy;
function readStrings "Read printable ASCII names from a fixed-width Unicode NPY array"
  input Integer bytes[:];
  output String values[:];
protected
  Integer codes[:,:]=readCodePoints(bytes),n;
algorithm
  values:=fill("",size(codes,1));
  for i in 1:size(codes,1) loop
    n:=size(codes,2);
    while n>0 loop
      if codes[i,n]<>0 then break; end if;
      n:=n-1;
    end while;
    values[i]:=Rumoca.IO.Bytes.ascii(codes[i,:],1,n);
  end for;
  annotation(Documentation(info="<html>
<p>Use for ASCII labels stored in fixed-width Unicode elements. Trailing zero padding is
removed before conversion. Use
<a href=\"modelica://Rumoca.IO.NumPy.readCodePoints\">readCodePoints</a> when labels contain
non-ASCII characters.</p>
</html>"));
end readStrings;
