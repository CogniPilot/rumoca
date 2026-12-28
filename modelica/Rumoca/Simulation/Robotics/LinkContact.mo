// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation.Robotics;
package LinkContact "Power-conjugate motion and load at floating-tree link origins"
  import Closure = Rumoca.MultiBodyLie.LoopClosure;

  function motion "Velocity and spin in world axes at each shell owner"
    input Integer link[:];
    input Integer parent[:];
    input Real p[size(parent,1),3],baseRotation[3,3],axis[size(parent,1)-1,3];
    input Integer coordinate[size(parent,1)+5];
    input Real multiplier[size(parent,1)+5],velocity[:];
    output Real twist[size(link,1),6];
  protected
    Real linear[size(parent,1),3],angular[size(parent,1),3],omega[3];
    Integer b;
  algorithm
    (linear,angular):=Closure.relativeMotion(parent,p,axis,
      {multiplier[i+5]*velocity[coordinate[i+5]] for i in 2:size(parent,1)});
    omega:=baseRotation*velocity[4:6];
    for i in 1:size(link,1) loop
      b:=link[i];
      twist[i,1:3]:=velocity[1:3]+cross(omega,p[b,:]-p[1,:])+linear[b,:];
      twist[i,4:6]:=omega+angular[b,:];
    end for;
    annotation(Inline=false);
  end motion;

  function effort "Accumulate world wrenches once from the leaves to the root"
    input Integer dofs;
    input Integer link[:];
    input Integer parent[:];
    input Real p[size(parent,1),3],baseRotation[3,3],axis[size(parent,1)-1,3];
    input Integer coordinate[size(parent,1)+5];
    input Real multiplier[size(parent,1)+5],wrench[size(link,1),6];
    output Real load[dofs] "World force, base-frame torque, independent hinge torques";
  protected
    Real net[size(parent,1),6];
    Integer k,j;
  algorithm
    net:=zeros(size(parent,1),6);
    load:=zeros(dofs);
    for i in 1:size(link,1) loop
      net[link[i],:]:=net[link[i],:]+wrench[i,:];
    end for;
    for b in size(parent,1):-1:2 loop
      k:=coordinate[b+5];
      load[k]:=load[k]+multiplier[b+5]*(axis[b-1,:]*net[b,4:6]);
      j:=parent[b];
      net[j,1:3]:=net[j,1:3]+net[b,1:3];
      net[j,4:6]:=net[j,4:6]+net[b,4:6]+cross(p[b,:]-p[j,:],net[b,1:3]);
    end for;
    load[1:3]:=net[1,1:3];
    load[4:6]:=transpose(baseRotation)*net[1,4:6];
    annotation(Inline=false);
  end effort;
end LinkContact;
