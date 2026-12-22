within Rumoca.Parsing.NumPy;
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
    values[i]:=Rumoca.Parsing.Bytes.ascii(codes[i,:],1,n);
  end for;
end readStrings;
