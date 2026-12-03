// SPDX-License-Identifier: Apache-2.0
within Trainer;
function verifyStructure "Beam patch tests, dense reference, profile bounds and constant-velocity tracer"
  output Boolean ok;
protected
  Real d[7],r[7],m[6],tip,distributed=3,force=4,span=2,ei=11;
  Real full[4,4]=[5,1,.2,0;1,6,-1,.4;.2,-1,7,2;0,.4,2,5];
  Real band[4,3]=[5,0,0;6,1,0;7,-1,.2;5,2,.4],rhs[4,2]=[1,3;0,2;-2,1;4,0],a[4,2],b[4,2];
  Real path[9,3],x[nDesign]=baseline,p[3],q[3],sample,exact,error=0;
  Boolean valid;
algorithm
  (a,valid):=Rumoca.LinearAlgebra.solveBandedSPD(band,rhs);
  assert(valid,"Banded factorization failed");
  (b,valid):=Rumoca.LinearAlgebra.solveSPD(full,rhs);
  assert(valid and max(abs(a-b))<1e-12 and max(abs(full*a-rhs))<1e-12,"Band versus dense SPD solution");
  band[1,1]:=-1;(a,valid):=Rumoca.LinearAlgebra.solveBandedSPD(band,rhs);
  assert(not valid,"Indefinite band was accepted");
  (d,r,m):=Rumoca.FEA.cantilever(fill(span/6,6),fill(ei,6),fill(distributed,6),force);
  tip:=(force*span^3/3+distributed*span^4/8)/ei;
  assert(abs(d[7]-tip)<1e-10 and abs(r[7]-(force*span^2/2+distributed*span^3/6)/ei)<1e-10 and
    abs(m[1]-force*span-distributed*span^2/2)<1e-10,"Beam solution versus analytic tip displacement, rotation and root moment");
  path:=Rumoca.CFD.VortexLattice.streamline({0,0,0},{2,0,.2},[0,0,0],[0,1,0],{.02},{0},.1,8);
  assert(max(abs(path[9,:]-{1.6,0,.16}))<1e-11,"Zero-circulation tracer drift");
  for j in 0:200 loop
    sample:=j/200;
    exact:=if j==0 or j==200 then 0 else 10*(.2969*sqrt(sample)-.126*sample-.3516*sample^2+.2843*sample^3-.1036*sample^4);
    error:=max(error,abs(exact-Rumoca.Polynomials.splineEvaluate(thicknessKnots,seedThickness,thicknessCurvature[:,1],sqrt(sample))));
    for mode in 0:3 loop
      x[5]:=0;x[11]:=mod(mode,2);x[12]:=div(mode,2);
      p:=point(x,1,0,sample,1);q:=point(x,1,0,sample,-1);
      assert(p[3]>=q[3]-1e-12 and (j<>0 and j<>200 or abs(p[3]-q[3])<1e-12),"Crossed or open spline section");
    end for;
  end for;
  assert(error<0.004,"Error reproducing the NACA thickness seed");
  ok:=true;
end verifyStructure;
