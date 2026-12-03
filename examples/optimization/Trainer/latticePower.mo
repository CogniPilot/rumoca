// SPDX-License-Identifier: Apache-2.0
within Trainer;
function latticePower "Cruise shaft power with induced drag from the trimmed open-air lattice"
  input Real x[:],speed;
  output Real power "Required shaft kW";
  output Real alpha,tail,panels[60,4,3],force[60,3];
protected
  Real merit,g[9],metrics[6],checks[nLimits],estimated;
  Real v[3],inducedDrag;
algorithm
  (merit,g,metrics,checks,estimated):=mission(x,speed);
  (alpha,tail):=trim(x,speed);
  v:=speed*{cos(alpha),0,sin(alpha)};
  panels:=lattice(x,tail);
  force:=Rumoca.CFD.VortexLattice.solve(panels,{v for j in 1:60},v,density=1.0555);
  inducedDrag:=sum({force[j,:]*v/speed for j in 1:60});
  assert(inducedDrag>=0,"Invalid induced drag from trimmed vortex lattice");
  power:=metrics[1]-estimated+inducedDrag*speed/780;
end latticePower;
