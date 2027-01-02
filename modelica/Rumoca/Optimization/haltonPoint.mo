// SPDX-License-Identifier: Apache-2.0
within Rumoca.Optimization;
function haltonPoint "Deterministic space-filling start in the open unit box"
  input Integer index(min=1);
  input Integer dimensions(min=1,max=16);
  output Real point[dimensions];
protected
  constant Integer base[16]={2,3,5,7,11,13,17,19,23,29,31,37,41,43,47,53};
  Integer digits;
  Real place;
algorithm
  assert(index>=1 and dimensions>=1 and dimensions<=size(base,1),"Invalid Halton index or dimension");
  for d in 1:dimensions loop
    digits:=index;
    place:=1;
    point[d]:=0;
    while digits>0 loop
      place:=place/base[d];
      point[d]:=point[d]+place*mod(digits,base[d]);
      digits:=div(digits,base[d]);
    end while;
  end for;
  annotation(Documentation(info="<html>
<p>The index starts at 1 and the dimension ranges from 1 to 16. The first point in two
dimensions is {1/2,1/3}. Map each coordinate to its interval by multiplying by the
interval width and adding the lower bound. Reuse the indices to repeat a set of
starts.</p>
</html>"));
end haltonPoint;
