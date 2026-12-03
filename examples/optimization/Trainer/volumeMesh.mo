// SPDX-License-Identifier: Apache-2.0
within Trainer;
function volumeMesh "Union four closed components before assembling the shared fluid topology"
  input Real x[:],tail;
  input Integer levels=1;
  output Rumoca.Meshing.PolyMesh mesh;
protected
  constant Integer base[3]={20,24,12};
  constant Real lo[3]={-6,-9,-3},hi[3]={12,9,4.5};
  Integer n[3]=base*integer(2^levels),ids[n[1],n[2],n[3]],stride[n[1],n[2],n[3]];
  Integer fluid[n[1],n[2],n[3]]=fill(0,n[1],n[2],n[3]),width[n[1],n[2],n[3]]=fill(integer(2^levels),n[1],n[2],n[3]);
  Integer cells=0,h;
algorithm
  for component in 1:4 loop
    if component==4 then
      (ids,stride):=Rumoca.Meshing.classifyAndRefine(lo,hi,base,levels,body(x),captureThinSolids=true);
    else
      (ids,stride):=Rumoca.Meshing.classifyAndRefine(lo,hi,base,levels,skin(x,tail,component),captureThinSolids=true);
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
  mesh:=Rumoca.Meshing.buildTopology(fluid,width,cells,lo,hi);
end volumeMesh;
