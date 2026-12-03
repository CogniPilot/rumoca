// SPDX-License-Identifier: Apache-2.0
within Rumoca.CFD.FiniteVolume;
function inverseDiagonal "Cache the Jacobi preconditioner for a fixed face graph"
  input Integer cells,owner[:],neighbour[size(owner,1)];
  input Real weight[size(owner,1)];
  output Real inverse[cells]=zeros(cells);
protected
  Integer f=1,c=1;
algorithm
  while f<=size(owner,1) loop
    assert(owner[f]>=1 and owner[f]<=cells and neighbour[f]>=1 and neighbour[f]<=cells and
      owner[f]<>neighbour[f] and weight[f]>0,"Invalid internal pressure face");
    inverse[owner[f]]:=inverse[owner[f]]+weight[f];
    inverse[neighbour[f]]:=inverse[neighbour[f]]+weight[f];
    f:=f+1;
  end while;
  while c<=cells loop
    if inverse[c]>0 then inverse[c]:=1/inverse[c];end if;
    c:=c+1;
  end while;
end inverseDiagonal;
