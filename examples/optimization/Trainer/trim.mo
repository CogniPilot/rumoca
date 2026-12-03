// SPDX-License-Identifier: Apache-2.0
within Trainer;
function trim "Trim the coupled wing and tail to the mission weight and zero pitching moment"
  input Real x[:],speed,bend[:]=zeros(0);
  input Integer strips[3]={10,6,4},rows=3;
  output Real alpha,tail;
protected
  Integer n=sum(strips)*rows;
  Real value,g[nDesign],r[6],c[nLimits],d[nDesign]=lower+(upper-lower).*x;
  Real corners[n,4,3],f[n,3],v[3],centre[3],moment[3],residual[2,3],jac[2,2],update[2],a,t;
algorithm
  (value,g,r,c):=mission(x,speed);
  alpha:=0.06;tail:=-0.05;
  for iter in 1:12 loop
    for sample in 1:3 loop
      a:=alpha+(if sample==2 then 0.0001 else 0);
      t:=tail+(if sample==3 then 0.0001 else 0);
      corners:=lattice(x,t,strips,rows,bend);
      v:=speed*{cos(a),0,sin(a)};
      f:=Rumoca.CFD.VortexLattice.solve(corners,{v for j in 1:n},v,density=1.0555);
      moment:=zeros(3);
      for j in 1:n loop
        centre:=0.375*(corners[j,1,:]+corners[j,4,:])+0.125*(corners[j,2,:]+corners[j,3,:]);
        moment:=moment+cross(centre-{(c[15]-0.25)*d[2]/d[1],0,0},f[j,:]);
      end for;
      residual[:,sample]:={sum(f[:,3])*cos(a)-sum(f[:,1])*sin(a)-r[2]*9.81,moment[2]};
    end for;
    if max(abs(residual[:,1]))<0.02 then return; end if;
    jac[:,1]:=(residual[:,2]-residual[:,1])/0.0001;
    jac[:,2]:=(residual[:,3]-residual[:,1])/0.0001;
    update:=Rumoca.CFD.VortexLattice.solveCirculation(jac,-residual[:,1]);
    alpha:=alpha+update[1];tail:=tail+update[2];
  end for;
  assert(false,"Cruise lift and pitching moment failed to trim");
end trim;
