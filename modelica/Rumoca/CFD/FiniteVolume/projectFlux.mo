// SPDX-License-Identifier: Apache-2.0
within Rumoca.CFD.FiniteVolume;
function projectFlux "Project internal volume flux onto cellwise continuity with prescribed boundary flux"
  input Integer owner[:],neighbour[size(owner,1)];
  input Real weight[size(owner,1)] "Positive metric per internal face";
  input Real invDiagonal[:],boundaryOutflow[size(invDiagonal,1)] "Fixed outward boundary flux summed by cell";
  input Real predictor[size(owner,1)] "Internal flux positive from owner to neighbour";
  input Real tolerance(min=0) "Absolute tolerance on L2 norm of net cell outflows (m3/s)";
  input Integer maxIterations(min=0);
  output Real flux[size(owner,1)]=predictor,impulse[size(invDiagonal,1)]=zeros(size(invDiagonal,1));
  output Integer iterations=0;
  output Real imbalance "True L2 norm of final net cell outflows";
protected
  Real r[size(invDiagonal,1)]=-boundaryOutflow,z[size(invDiagonal,1)],d[size(invDiagonal,1)],ad[size(invDiagonal,1)];
  Real rz,nextRz,curvature,alpha;
  Integer f=1;
algorithm
  // Closed compartments have a free pressure constant. Only pressure differences enter the flux.
  while f<=size(owner,1) loop
    r[owner[f]]:=r[owner[f]]-predictor[f]; r[neighbour[f]]:=r[neighbour[f]]+predictor[f];
    f:=f+1;
  end while;
  z:=invDiagonal.*r; d:=z; rz:=r*z;
  while r*r>tolerance^2 and iterations<maxIterations and rz>0 loop
    ad:=pressureProduct(owner,neighbour,weight,d);
    curvature:=d*ad;
    if curvature>0 then
      alpha:=rz/curvature;
      impulse:=impulse+alpha*d; r:=r-alpha*ad;
      z:=invDiagonal.*r; nextRz:=r*z;
      d:=z+(nextRz/rz)*d; rz:=nextRz;
      iterations:=iterations+1;
    else
      rz:=0;
    end if;
  end while;
  r:=boundaryOutflow;
  f:=1;
  while f<=size(owner,1) loop
    flux[f]:=predictor[f]+weight[f]*(impulse[owner[f]]-impulse[neighbour[f]]);
    r[owner[f]]:=r[owner[f]]+flux[f]; r[neighbour[f]]:=r[neighbour[f]]-flux[f];
    f:=f+1;
  end while;
  imbalance:=sqrt(r*r);
end projectFlux;
