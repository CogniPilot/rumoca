// SPDX-License-Identifier: Apache-2.0
within Rumoca.CFD.FiniteVolume;
function pressureProduct "Apply the weighted graph Laplacian using each internal face once"
  input Integer owner[:],neighbour[size(owner,1)];
  input Real weight[size(owner,1)],p[:];
  output Real result[size(p,1)]=zeros(size(p,1));
protected
  Integer f=1,o,n;
  Real flux;
algorithm
  while f<=size(owner,1) loop
    o:=owner[f]; n:=neighbour[f];
    flux:=weight[f]*(p[o]-p[n]);
    result[o]:=result[o]+flux;
    result[n]:=result[n]-flux;
    f:=f+1;
  end while;
end pressureProduct;
