// SPDX-License-Identifier: Apache-2.0
within Trainer;
function volumeMesh "Assemble the finite volume topology of the current aircraft geometry"
  input Real x[:],tail;
  input Integer levels=1;
  input Real bend[:]=zeros(0);
  output Rumoca.Meshing.PolyMesh mesh;
protected
  Integer fluid[:,:,:],width[:,:,:],cells;
algorithm
  (fluid,width,cells):=classifyVolume(x,tail,levels,bend);
  mesh:=Rumoca.Meshing.buildTopology(fluid,width,cells,domainLo,domainHi);
end volumeMesh;
