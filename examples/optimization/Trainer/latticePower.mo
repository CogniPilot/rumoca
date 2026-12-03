// SPDX-License-Identifier: Apache-2.0
within Trainer;
function latticePower "Cruise shaft power with induced drag from the trimmed open-air lattice"
  input Real x[:],speed,bend[:]=zeros(0);
  input Integer strips[3]={10,6,4},rows=3;
  output Real power "Required shaft kW";
  output Real alpha,tail,panels[sum(strips)*rows,4,3],force[sum(strips)*rows,3],gamma[sum(strips)*rows];
protected
  Real merit,g[nDesign],metrics[6],checks[nLimits],estimated;
  Real v[3],inducedDrag,effective[sum(strips)*rows,3];
algorithm
  (merit,g,metrics,checks,estimated):=mission(x,speed);
  (alpha,tail):=trim(x,speed,bend,strips,rows);
  v:=speed*{cos(alpha),0,sin(alpha)};
  panels:=lattice(x,tail,strips,rows,bend);
  (force,effective,gamma):=Rumoca.CFD.VortexLattice.solve(panels,{v for j in 1:sum(strips)*rows},v,density=1.0555);
  inducedDrag:=sum({force[j,:]*v/speed for j in 1:sum(strips)*rows});
  assert(inducedDrag>=0,"Invalid induced drag from trimmed vortex lattice");
  power:=metrics[1]-estimated+inducedDrag*speed/780;
end latticePower;
