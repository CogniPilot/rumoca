// SPDX-License-Identifier: Apache-2.0
within Trainer;
function body "Outward-wound ellipsoidal fuselage triangles"
  input Real x[:];input Integer rings=8,sectors=12;
  output Real triangles[2*(rings-1)*sectors,3,3];
protected
  Real d[9]=lower+(upper-lower).*x,p[rings+1,sectors,3],a,b;
  Integer n=0,k;
algorithm
  for i in 1:rings+1 loop
    a:=3.141592653589793*(i-1)/rings;
    for j in 1:sectors loop
      b:=2*3.141592653589793*(j-1)/sectors;
      p[i,j,:]:={d[6]*(0.22-0.5*cos(a)),if i==1 or i==rings+1 then 0 else d[7]*sin(a)*cos(b),if i==1 or i==rings+1 then 0 else 1.1*d[7]*sin(a)*sin(b)};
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
