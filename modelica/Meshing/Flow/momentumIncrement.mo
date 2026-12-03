// SPDX-License-Identifier: Apache-2.0
within Meshing.Flow;
function momentumIncrement "Explicit upwind convection and two-point viscous transport of cell velocity"
  input Integer owner[:],neighbour[size(owner,1)],wallOwner[:];
  input Real flux[size(owner,1)],conductance[size(owner,1)] "Viscous conductance nu*A/d in m3/s";
  input Real wallConductance[size(wallOwner,1)] "Stationary no-slip wall, nu*A/d to wall";
  input Real volume[:],velocity[size(volume,1),3],boundaryTransport[size(volume,1),3]
    "Incoming momentum minus outgoing momentum on prescribed open boundaries, m4/s2";
  input Real dt;
  output Real du[size(volume,1),3];
protected
  Integer f=1,c=1,o,n;
  Real transfer[3];
algorithm
  du:=boundaryTransport;
  while f<=size(owner,1) loop
    o:=owner[f]; n:=neighbour[f];
    transfer:=flux[f]*(if flux[f]>=0 then velocity[o,:] else velocity[n,:])
      +conductance[f]*(velocity[o,:]-velocity[n,:]);
    du[o,:]:=du[o,:]-transfer; du[n,:]:=du[n,:]+transfer;
    f:=f+1;
  end while;
  f:=1;
  while f<=size(wallOwner,1) loop
    o:=wallOwner[f]; du[o,:]:=du[o,:]-wallConductance[f]*velocity[o,:];
    f:=f+1;
  end while;
  while c<=size(volume,1) loop
    du[c,:]:=(dt/volume[c])*du[c,:]; c:=c+1;
  end while;
end momentumIncrement;
