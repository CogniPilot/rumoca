// SPDX-License-Identifier: Apache-2.0
within Rumoca.CFD;
function sourcePanelPressure "Exterior potential flow around a closed triangular body"
  input Real triangles[:,3,3] "Outward-wound triangles [m]";
  input Real upstream[3] "Uniform incident velocity [m/s]";
  output Real cp[size(triangles,1)] "Pressure relative to free stream divided by dynamic pressure";
  output Real strength[size(triangles,1)] "Source sheet strength [m/s]";
protected
  Integer n=size(triangles,1);
  Real influence[n,n],centres[n,3],normal[n,3],area[n],unitVelocity[n,n,3];
  Real delta[3],velocity[3],rhs[n],speedSquared=upstream*upstream;
algorithm
  assert(n>=4 and speedSquared>0,"Provide a closed surface and a nonzero incident velocity");
  for i in 1:n loop
    centres[i,:]:=(triangles[i,1,:]+triangles[i,2,:]+triangles[i,3,:])/3;
    normal[i,:]:=cross(triangles[i,2,:]-triangles[i,1,:],triangles[i,3,:]-triangles[i,1,:]);
    area[i]:=0.5*sqrt(normal[i,:]*normal[i,:]);
    assert(area[i]>0,"Degenerate source panel");
    normal[i,:]:=normal[i,:]/(2*area[i]);
    rhs[i]:=-upstream*normal[i,:];
  end for;
  for i in 1:n loop
    for j in 1:n loop
      if i==j then
        unitVelocity[i,j,:]:=0.5*normal[i,:];
      else
        velocity:=zeros(3);
        for k in 1:3 loop
          delta:=centres[i,:]-(centres[j,:]+triangles[j,k,:])/2;
          velocity:=velocity+delta/(delta*delta)^1.5;
        end for;
        unitVelocity[i,j,:]:=area[j]*VortexLattice.inverseFourPi*velocity/3;
      end if;
      influence[i,j]:=normal[i,:]*unitVelocity[i,j,:];
    end for;
  end for;
  strength:=VortexLattice.solveCirculation(influence,rhs);
  assert(max(abs(influence*strength-rhs))<=1e-7*sqrt(speedSquared),"Source-panel normal velocity residual exceeded tolerance");
  for i in 1:n loop
    velocity:=upstream;
    for j in 1:n loop
      velocity:=velocity+strength[j]*unitVelocity[i,j,:];
    end for;
    cp[i]:=1-velocity*velocity/speedSquared;
  end for;
  annotation(Documentation(info="<html><p>Constant source strength on each flat triangle. Three-point quadrature approximates interactions between distinct panels. The self term uses the exterior normal jump and neglects the in-plane self velocity. Use reasonably uniform panels and check refinement. Bernoulli pressure is for steady, incompressible, irrotational flow past a nonlifting body.</p></html>"));
end sourcePanelPressure;
