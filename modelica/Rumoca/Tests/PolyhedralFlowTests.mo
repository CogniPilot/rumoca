// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model PolyhedralFlowTests "Through-flow, isolated cell, closed walls and boundary incompatibility"
  function check
    import Rumoca.Meshing.Flow.{inverseDiagonal,projectFlux,momentumIncrement};
    output Real result;
  protected
    Integer owner[2]={1,2},other[2]={2,3},iterations;
    Real weights[2]={2,4},inv[4],q[2],p[4],imbalance,du[4,3];
    Real u[1,3],boundaryFlux[4],cfl;
    Real samples[4,3]={{1,1,1},{2,2,1},{1,2,2},{2,1,2}}, velocities[4,3],curl[3];
    Boolean valid;
  algorithm
    inv:=inverseDiagonal(4,owner,other,weights);
    (q,p,iterations,imbalance):=projectFlux(owner,other,weights,inv,{-1,0,1,0},{0.2,0.6},1e-12,8);
    assert(imbalance<1e-12 and max(abs(q .- 1))<1e-12 and iterations<=3,"Through-flow projection");
    (q,p,iterations,imbalance):=projectFlux(owner,other,weights,inv,{0,0,0,1},{0,0},1e-12,8);
    assert(abs(imbalance-1)<1e-12,"An isolated source cannot be projected away");
    du:=momentumIncrement(owner,other,{2},{0,0},{0,0},{0.1},ones(4),ones(4,3),zeros(4,3),0.5);
    assert(max(abs(du[2,:] .+ 0.05))<1e-12 and max(abs(du[1,:]))==0,"Wall shear survives zero wall flux");
    // An oblique tetrahedral face carries the outflow of a uniform x-velocity.
    (u,boundaryFlux,imbalance,cfl,iterations):=Meshing.Flow.fixedBoundaryFlow(1,
      {1,1,1,1},{0,0,0,0},{1,4,7,10,13},{1,3,2,1,2,4,1,4,3,2,3,4},
      {{0,0,0},{1,0,0},{0,1,0},{0,0,1}},{1,1,1,1},{false},{{1,0,0}},
      0.001,{1,0,0},0.001,1e-12,1,8,0,0,4);
    assert(max(abs(u[1,:]-{1,0,0}))<1e-12 and imbalance<1e-12 and
      max(abs(boundaryFlux-{0,0,-0.5,0.5}))<1e-12,"Uniform flow on an oblique simplex");
    for j in 1:4 loop velocities[j,:]:=cross({1,2,3},samples[j,:])+{4,5,6};end for;
    (curl,valid):=Meshing.Flow.cellVorticity(samples,velocities);
    assert(valid and max(abs(curl-{2,4,6}))<1e-10,"Exact affine curl on skew neighbours");
    (curl,valid):=Meshing.Flow.cellVorticity({{0,0,0},{1,0,0},{0,1,0}},zeros(3,3));
    assert(not valid,"Coplanar neighbours cannot determine 3D curl");
    result:=du[2,1];
  end check;
  output Real verified=check();
end PolyhedralFlowTests;
