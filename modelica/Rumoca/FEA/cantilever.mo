// SPDX-License-Identifier: Apache-2.0
within Rumoca.FEA;
function cantilever "Plane Euler–Bernoulli bending under piecewise uniform transverse load"
  input Real length[:] "Element lengths [m], root to tip";
  input Real rigidity[size(length,1)] "Element EI [N.m2]";
  input Real load[size(length,1)] "Transverse load [N/m]";
  input Real tipForce=0 "Transverse tip force [N]";
  output Real displacement[size(length,1)+1],rotation[size(length,1)+1];
  output Real rootMoment[size(length,1)] "Element inboard bending moment [N.m]";
protected
  Integer n=size(length,1),i,j;
  Real stiffness[2*n,4]=zeros(2*n,4),rhs[2*n,1]=zeros(2*n,1),solution[2*n,1];
  Real element[4,4],equivalent[4],h,state[4];
  Boolean ok;
algorithm
  assert(n>0 and min(length)>0 and min(rigidity)>0,"Beam elements need positive length and EI");
  rhs[2*n-1,1]:=tipForce;
  for e in 1:n loop
    h:=length[e];
    element:=rigidity[e]/h^3*[12,6*h,-12,6*h;6*h,4*h^2,-6*h,2*h^2;-12,-6*h,12,-6*h;6*h,2*h^2,-6*h,4*h^2];
    equivalent:=load[e]*h*{0.5,h/12,0.5,-h/12};
    for a in 1:4 loop
      i:=2*e-4+a;
      if i>0 then
        rhs[i,1]:=rhs[i,1]+equivalent[a];
        for b in 1:4 loop
          j:=2*e-4+b;
          if j>0 and j<=i then stiffness[i,1+i-j]:=stiffness[i,1+i-j]+element[a,b];end if;
        end for;
      end if;
    end for;
  end for;
  (solution,ok):=Rumoca.LinearAlgebra.solveBandedSPD(stiffness,rhs);
  assert(ok,"Cantilever stiffness lost positive definiteness");
  displacement[1]:=0; rotation[1]:=0;
  for e in 1:n loop
    h:=length[e];displacement[e+1]:=solution[2*e-1,1];rotation[e+1]:=solution[2*e,1];
    state:={displacement[e],rotation[e],displacement[e+1],rotation[e+1]};
    rootMoment[e]:=load[e]*h^2/12-rigidity[e]/h^3*({6*h,4*h^2,-6*h,2*h^2}*state);
  end for;
end cantilever;
