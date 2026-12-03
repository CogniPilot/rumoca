// SPDX-License-Identifier: Apache-2.0
within Trainer;
function classifyVolume "Classify the deformed solids and number the Cartesian leaves used by the FV solve"
  input Real x[:],tail;
  input Integer levels=1;
  input Real bend[:]=zeros(0);
  output Integer fluid[baseGrid[1]*integer(2^levels),baseGrid[2]*integer(2^levels),baseGrid[3]*integer(2^levels)];
  output Integer width[size(fluid,1),size(fluid,2),size(fluid,3)],cells=0;
protected
  Integer n[3]=baseGrid*integer(2^levels),ids[n[1],n[2],n[3]],stride[n[1],n[2],n[3]],h;
algorithm
  fluid:=fill(0,n[1],n[2],n[3]);width:=fill(integer(2^levels),n[1],n[2],n[3]);
  for component in 1:4 loop
    if component==4 then
      (ids,stride):=Rumoca.Meshing.classifyAndRefine(domainLo,domainHi,baseGrid,levels,body(x),captureThinSolids=true);
    else
      (ids,stride):=Rumoca.Meshing.classifyAndRefine(domainLo,domainHi,baseGrid,levels,skin(x,tail,component,bend=bend),captureThinSolids=true);
    end if;
    for k in 1:n[3] loop for j in 1:n[2] loop for i in 1:n[1] loop
      if ids[i,j,k]<0 then fluid[i,j,k]:=-1;
      else width[i,j,k]:=min(width[i,j,k],stride[i,j,k]);end if;
    end for;end for;end for;
  end for;
  for k in 1:n[3] loop for j in 1:n[2] loop for i in 1:n[1] loop
    if fluid[i,j,k]==0 then
      cells:=cells+1;h:=width[i,j,k];
      fluid[i:i+h-1,j:j+h-1,k:k+h-1]:=fill(cells,h,h,h);
    end if;
  end for;end for;end for;
end classifyVolume;
