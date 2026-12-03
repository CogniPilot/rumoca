// SPDX-License-Identifier: Apache-2.0
within Trainer;
function verifyPanels "Check fuselage solver against the analytic sphere pressure distribution"
  output Real rms;
protected
  Real triangles[168,3,3]=body(baseline,ellipsoid=true),p[3],cp[168],area,total=0,sumError=0;
  Real d[nDesign]=lower+(upper-lower).*baseline;
algorithm
  for i in 1:168 loop
    for j in 1:3 loop
      triangles[i,j,:]:={(triangles[i,j,1]-0.22*d[6])/(0.5*d[6]),triangles[i,j,2]/d[7],triangles[i,j,3]/(1.1*d[7])};
    end for;
  end for;
  cp:=Rumoca.CFD.sourcePanelPressure(triangles,{1,0,0});
  for i in 1:168 loop
    p:=(triangles[i,1,:]+triangles[i,2,:]+triangles[i,3,:])/3;
    area:=sqrt(cross(triangles[i,2,:]-triangles[i,1,:],triangles[i,3,:]-triangles[i,1,:])*
               cross(triangles[i,2,:]-triangles[i,1,:],triangles[i,3,:]-triangles[i,1,:]))/2;
    total:=total+area;sumError:=sumError+area*(cp[i]-(1-2.25*(1-p[1]^2/(p*p))))^2;
  end for;
  rms:=sqrt(sumError/total);
  assert(rms<0.20,"Sphere Cp area-weighted RMS error exceeds coarse-mesh tolerance");
end verifyPanels;
