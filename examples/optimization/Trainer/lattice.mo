// SPDX-License-Identifier: Apache-2.0
within Trainer;
function lattice "Wing, horizontal tail and fin with a cosine-spaced chord grid"
  input Real x[:],tailIncidence=0;
  input Integer strips[3]={10,6,4},rows=3;
  input Real bend[:]=zeros(0) "Symmetric vertical deflection at equally spaced half-span nodes, m";
  output Real panels[sum(strips)*rows,4,3];
  output Integer nextPanel[size(panels,1)],trailing[sum(strips)];
protected
  Real eta[2],s[2];
  Integer n=0,strip=0;
algorithm
  for surface in 1:3 loop
    for j in 1:strips[surface] loop
      strip:=strip+1;
      eta:={if surface==3 then (j+k-2)/strips[surface] else 2*(j+k-2)/strips[surface]-1 for k in 1:2};
      for i in 1:rows loop
        n:=n+1;
        s:={0.5*(1-cos(3.141592653589793*(i+k-2)/rows)) for k in 1:2};
        panels[n,:,:]:={point(x,surface,eta[1],s[1],0,tailIncidence,bend),point(x,surface,eta[1],s[2],0,tailIncidence,bend),
          point(x,surface,eta[2],s[2],0,tailIncidence,bend),point(x,surface,eta[2],s[1],0,tailIncidence,bend)};
        nextPanel[n]:=if i==rows then 0 else n+1;
      end for;
      trailing[strip]:=n;
    end for;
  end for;
end lattice;
