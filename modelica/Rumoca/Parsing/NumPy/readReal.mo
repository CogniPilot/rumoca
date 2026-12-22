within Rumoca.Parsing.NumPy;
function readReal "Decode a real, integer or boolean NPY array in its stored order"
  import B=Rumoca.Parsing.Bytes;
  input Integer bytes[:];
  output Real values[:];
protected
  Header h=info(bytes);
  String kind;
  Integer width,p,ebits,exponent,bias;
  Boolean little,negative;
  Real hi,lo,fraction,signValue;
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
      ebits:=if width==4 then 8 else 11;
      bias:=if width==4 then 127 else 1023;
      fraction:=mod(hi,2.0^(31-ebits))/2.0^(31-ebits)+lo/2.0^52;
      exponent:=integer(mod(floor(hi/2.0^(31-ebits)),2.0^ebits));
      assert(exponent<>2^ebits-1,"Non-finite NPY value");
      signValue:=if negative then -1 else 1;
      values[i]:=signValue*(if exponent==0 then fraction*2.0^(1-bias) else (1+fraction)*2.0^(exponent-bias));
    else
      if kind=="i" and negative then hi:=hi-2.0^(8*min(width,4)); end if;
      values[i]:=if width==8 then hi*4294967296.0+lo else hi;
    end if;
  end for;
end readReal;
