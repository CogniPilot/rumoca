// SPDX-License-Identifier: Apache-2.0
within Rumoca.Marine.Hydrodynamics;
function oscillatingFoilForce "Lift perpendicular to local flow, profile and induced drag opposite velocity"
  input Real u,w,angle,area,water;
  input Real rho(unit="kg/m3")=1025;
  output Real fx,fz;
protected Real v,alpha,s,c,cl,cd,k;
algorithm
  v:=sqrt(u*u+w*w+.000001);
  alpha:=angle-atan2(w,u+.000001);
  s:=sin(alpha);c:=cos(alpha);
  cl:=1.28*tanh(4.1*s*c)*c;
  cd:=.021+.075*cl^2+1.1*s^2;
  k:=.5*rho*area*water*v;
  fx:=k*(-cl*w-cd*u);
  fz:=k*(cl*u-cd*w);
end oscillatingFoilForce;
