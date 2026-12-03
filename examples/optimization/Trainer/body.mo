// SPDX-License-Identifier: Apache-2.0
within Trainer;
function body "Closed fuselage loft through nose, cowling, cabin and tail stations"
  input Real x[:];input Integer rings=8,sectors=12;
  input Boolean ellipsoid=false "Use the calibration ellipsoid for the analytic sphere test";
  output Real triangles[2*(rings-1)*sectors,3,3];
protected
  Real d[nDesign]=lower+(upper-lower).*x,p[rings+1,sectors,3],a,b;
  constant Real station[9]={0,.05,.15,.28,.43,.54,.70,.90,1};
  constant Real breadth[9]={0,.58,.82,1,1,.85,.55,.22,0},roof[9]={0,.36,.45,1.10,1.10,.81,.53,.34,.24},keel[9]={0,-.52,-.87,-1.10,-1.10,-.88,-.53,-.09,.24};
  Real f,axial,width,top,bottom;
  Integer n=0,k;
algorithm
  for i in 1:rings+1 loop
    a:=3.141592653589793*(i-1)/rings;
    f:=(i-1)*8/rings; k:=min(8,1+integer(f)); f:=f-(k-1);
    axial:=(1-f)*station[k]+f*station[k+1];width:=(1-f)*breadth[k]+f*breadth[k+1];
    top:=(1-f)*roof[k]+f*roof[k+1];bottom:=(1-f)*keel[k]+f*keel[k+1];
    for j in 1:sectors loop
      b:=2*3.141592653589793*(j-1)/sectors;
      p[i,j,:]:=if not ellipsoid then {d[6]*(axial-.28),d[7]*width*cos(b),d[7]*((top+bottom)+(top-bottom)*sin(b))/2} else {d[6]*(0.22-0.5*cos(a)),if i==1 or i==rings+1 then 0 else d[7]*sin(a)*cos(b),if i==1 or i==rings+1 then 0 else 1.1*d[7]*sin(a)*sin(b)};
    end for;
  end for;
  for i in 1:rings loop
    for j in 1:sectors loop
      k:=1+mod(j,sectors);
      if i>1 then
        n:=n+1;triangles[n,:,:]:={p[i,j,:],p[i,k,:],p[i+1,j,:]};
      end if;
      if i<rings then
        n:=n+1;triangles[n,:,:]:={p[i+1,j,:],p[i,k,:],p[i+1,k,:]};
      end if;
    end for;
  end for;
end body;
