// SPDX-License-Identifier: Apache-2.0
within Rumoca.CFD.FiniteVolume;
function fixedBoundaryFlow "First-order transient FV baseline with prescribed outer velocity and stationary no-slip walls"
  input Integer cells, owner[:], neighbour[size(owner,1)], first[size(owner,1)+1], corners[:];
  input Real points[:,3];
  input Integer patch[size(owner,1)];
  input Boolean wallPatch[:] "True for stationary no-slip, false for a prescribed velocity";
  input Real outerVelocity[size(wallPatch,1),3],nu(min=0) "Kinematic viscosity in m2/s";
  input Real initialVelocity[3],dt(min=0),fluxTolerance(min=0);
  input Integer steps(min=0),maxIterations(min=1);
  input Integer internalCount,wallCount,openCount "Mesh-invariant dimensions of the three face sets";
  output Real velocity[cells,3],flux[size(owner,1)]=zeros(size(owner,1));
  output Real imbalance,maxCourant;
  output Integer pressureIterations=0;
protected
  Integer internal[internalCount]=fill(0,internalCount);
  Integer o[internalCount]=fill(0,internalCount),n[internalCount]=fill(0,internalCount);
  Integer openPatch[openCount]=fill(0,openCount),oo[openCount]=fill(0,openCount);
  Integer wo[wallCount]=fill(0,wallCount),i=0,w=0,b=0,p,it;
  Real area[size(owner,1),3],xf[size(owner,1),3],vol[cells],xc[cells,3],d[3];
  Real g[internalCount]=zeros(internalCount),gw[wallCount]=zeros(wallCount),blend[internalCount]=zeros(internalCount);
  Real faceArea[internalCount,3]=zeros(internalCount,3);
  Real conductance[internalCount];
  Real q[internalCount],qStar[internalCount]=zeros(internalCount),qb[openCount]=zeros(openCount),boundary[cells]=zeros(cells);
  Real inverse[cells],potential[cells],du[cells,3],transport[cells,3];
  Real boundaryMoment[cells,3]=zeros(cells,3),faceLocation[internalCount,3]=zeros(internalCount,3);
  Real courant[cells],viscRate[cells]=zeros(cells);
algorithm
  assert(dt>0 and nu>=0 and steps>=0 and fluxTolerance>=0 and maxIterations>0,"Invalid time step, viscosity, tolerance or iteration count");
  (area,xf,vol,xc):=geometry(cells,owner,neighbour,first,corners,points);
  for f in 1:size(owner,1) loop
    p:=patch[f];
    assert(if neighbour[f]>0 then p==0 else p>0 and p<=size(wallPatch,1),"Invalid boundary patch");
    if neighbour[f]>0 then
      i:=i+1; internal[i]:=f; o[i]:=owner[f]; n[i]:=neighbour[f];
      faceArea[i,:]:=area[f,:]; faceLocation[i,:]:=xf[f,:]; d:=xc[n[i],:]-xc[o[i],:];
      assert(area[f,:]*d>0,"Invalid internal face orientation");
      g[i]:=(area[f,:]*area[f,:])/(area[f,:]*d);
      blend[i]:=min(1,max(0,(area[f,:]*(xf[f,:]-xc[o[i],:]))/(area[f,:]*d)));
      qStar[i]:=area[f,:]*initialVelocity;
      viscRate[o[i]]:=viscRate[o[i]]+nu*g[i]; viscRate[n[i]]:=viscRate[n[i]]+nu*g[i];
    elseif wallPatch[p] then
      w:=w+1; wo[w]:=owner[f]; d:=xf[f,:]-xc[wo[w],:];
      assert(area[f,:]*d>0,"Invalid wall face orientation");
      gw[w]:=nu*(area[f,:]*area[f,:])/(area[f,:]*d);
      viscRate[wo[w]]:=viscRate[wo[w]]+gw[w];
    else
      b:=b+1; openPatch[b]:=p; oo[b]:=owner[f];
      qb[b]:=area[f,:]*outerVelocity[p,:]; flux[f]:=qb[b];
      boundary[oo[b]]:=boundary[oo[b]]+qb[b];
      boundaryMoment[oo[b],:]:=boundaryMoment[oo[b],:]+qb[b]*(xf[f,:]-xc[oo[b],:]);
    end if;
  end for;
  assert(i==internalCount and w==wallCount and b==openCount,"Boundary counts disagree with face topology");
  conductance:=nu*g;
  inverse:=inverseDiagonal(cells,o,n,g);
  maxCourant:=0;
  // The first projection initializes an impermeable, discretely divergence-free field.
  for step in 0:steps loop
    (q,potential,it,imbalance):=projectFlux(o,n,g,inverse,boundary,qStar,fluxTolerance,maxIterations);
    assert(imbalance<=fluxTolerance,"Pressure projection residual "+String(imbalance)+" exceeds tolerance "+String(fluxTolerance));
    pressureIterations:=pressureIterations+it;
    velocity:=boundaryMoment;
    courant:=zeros(cells);
    for f in 1:openCount loop courant[oo[f]]:=courant[oo[f]]+abs(qb[f]);end for;
    for f in 1:internalCount loop
      flux[internal[f]]:=q[f];
      velocity[o[f],:]:=velocity[o[f],:]+q[f]*(faceLocation[f,:]-xc[o[f],:]);
      velocity[n[f],:]:=velocity[n[f],:]-q[f]*(faceLocation[f,:]-xc[n[f],:]);
      courant[o[f]]:=courant[o[f]]+abs(q[f]);courant[n[f]]:=courant[n[f]]+abs(q[f]);
    end for;
    for c in 1:cells loop velocity[c,:]:=velocity[c,:]/vol[c];end for;
    maxCourant:=max(maxCourant,max(dt*(0.5*courant+viscRate)./vol));
    if step<steps then
      assert(maxCourant<=1,"Explicit transport time step exceeds local advection/diffusion budget");
      transport:=zeros(cells,3);
      for f in 1:openCount loop
        transport[oo[f],:]:=transport[oo[f],:]-upwindFlux(qb[f],
          velocity[oo[f],:],outerVelocity[openPatch[f],:]);
      end for;
      du:=momentumIncrement(o,n,wo,q,conductance,gw,vol,velocity,transport,dt);
      for f in 1:internalCount loop
        qStar[f]:=q[f]+faceArea[f,:]*((1-blend[f])*du[o[f],:]+blend[f]*du[n[f],:]);
      end for;
    end if;
  end for;
end fixedBoundaryFlow;
