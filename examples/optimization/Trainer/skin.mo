// SPDX-License-Identifier: Apache-2.0
within Trainer;
function skin "Watertight finite-thickness spline wing or tail for volume meshing"
  input Real x[:],tail;input Integer surface,ns=8,nc=8;
  input Real bend[:]=zeros(0);
  output Real triangles[4*ns*nc+4*(nc-1),3,3];
protected
  Real nodes[ns+1,nc+1,2,3],eta,s;
  Integer n=0;
algorithm
  for j in 1:ns+1 loop
    eta:=if surface==3 then (j-1)/ns else 2*(j-1)/ns-1;
    for i in 1:nc+1 loop
      s:=(1-cos(3.141592653589793*(i-1)/nc))/2;
      for side in 1:2 loop nodes[j,i,side,:]:=point(x,surface,eta,s,3-2*side,tail,bend);end for;
    end for;
  end for;
  for j in 1:ns loop
    for i in 1:nc loop
      for side in 1:2 loop
        n:=n+1;triangles[n,:,:]:={nodes[j,i,side,:],nodes[j,i+1,side,:],nodes[j+1,i+1,side,:]};
        n:=n+1;triangles[n,:,:]:={nodes[j,i,side,:],nodes[j+1,i+1,side,:],nodes[j+1,i,side,:]};
      end for;
    end for;
  end for;
  for tip in 1:2 loop
    for i in 1:nc loop
      if i>1 then
        n:=n+1;triangles[n,:,:]:={nodes[1+(tip-1)*ns,i,1,:],nodes[1+(tip-1)*ns,i,2,:],nodes[1+(tip-1)*ns,i+1,1,:]};
      end if;
      if i<nc then
        n:=n+1;triangles[n,:,:]:={nodes[1+(tip-1)*ns,i,2,:],nodes[1+(tip-1)*ns,i+1,2,:],nodes[1+(tip-1)*ns,i+1,1,:]};
      end if;
    end for;
  end for;
end skin;
