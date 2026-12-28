// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model LinkContactTests "Power and Jacobian checks on a floating tree with coupled joints"
  function check "Compare the two tree passes to independently assembled point Jacobians"
    import C = Rumoca.Collision.PyramidalContact;
    import Links = Rumoca.Simulation.Robotics.LinkContact;
    import Rot = Rumoca.LieGroups.SO3.Quat;
    import Tree = Rumoca.MultiBodyLie.Math;
    input Integer dofs;
    input Integer link[:],parent[:],coordinate[size(parent,1)+5];
    input Real multiplier[size(parent,1)+5];
    input Real offset[size(parent,1)-1,3],mount[size(parent,1)-1,3,3],axis[size(parent,1)-1,3];
    input Real phase;
    output Real error[3] "Largest motion, generalized effort and power discrepancies";
  protected
    Integer n=size(parent,1),b;
    Real p[size(parent,1),3],R[size(parent,1),3,3],worldAxis[size(parent,1)-1,3];
    Real turns[size(parent,1)-1,3,3];
    Real speed[dofs],rate[size(parent,1)+5],angle[size(parent,1)-1];
    Real translation[3,size(parent,1)+5],rotation[3,size(parent,1)+5];
    Real expected[size(parent,1)+5],reduced[dofs],effort[dofs];
    Real twist[size(link,1),6],load[size(link,1),6];
  algorithm
    speed:={sin(phase+i) for i in 1:dofs};
    rate:={speed[coordinate[i]]*multiplier[i] for i in 1:n+5};
    angle:={.23*rate[i+6] for i in 1:n-1};
    for i in 1:n-1 loop
      turns[i,:,:]:=Tree.axisRotation(axis[i,:],angle[i]);
    end for;
    (p,R):=Tree.revoluteTreePose(parent,offset,mount,axis,angle,
      {.3,-.4,.8},Rot.to_DCM(Rot.exp_map({.2,-.15,.9})),turns);
    worldAxis:={R[i+1,:,:]*axis[i,:] for i in 1:n-1};
    load:={{cos(i*j+phase) for j in 1:6} for i in 1:size(link,1)};
    twist:=Links.motion(link,parent,p,R[1,:,:],worldAxis,coordinate,multiplier,speed);
    effort:=Links.effort(dofs,link,parent,p,R[1,:,:],worldAxis,coordinate,multiplier,load);
    error:=zeros(3);
    expected:=zeros(n+5);
    for i in 1:size(link,1) loop
      b:=link[i];
      (translation,rotation):=C.pointJacobians(b,n+5,parent,
        {if j==1 then 1 else j+5 for j in 1:n},{if j==1 then 6 else 1 for j in 1:n},
        {j-1 for j in 1:n},p,R,p[2:n,:],worldAxis,p[b,:]);
      error[1]:=max(error[1],max(abs(twist[i,:]-cat(1,translation*rate,rotation*rate))));
      expected:=expected+transpose(translation)*load[i,1:3]+transpose(rotation)*load[i,4:6];
    end for;
    reduced:=zeros(dofs);
    for i in 1:n+5 loop
      reduced[coordinate[i]]:=reduced[coordinate[i]]+multiplier[i]*expected[i];
    end for;
    error[2]:=max(abs(effort-reduced));
    error[3]:=abs(effort*speed-sum(twist[i,:]*load[i,:] for i in 1:size(link,1)));
    assert(max(error)<1e-10,"Tree contact motion, load or power did not match the point Jacobian");
  end check;

  constant Real frame[3,3]=[1.,0,0;0,1,0;0,0,1];
  Real errors[3];
equation
  errors=check(8,{1,3,3,4},{0,1,2,1},{1,2,3,4,5,6,7,8,7},{1.,1,1,1,1,1,1,1,-1.7},
    [.1,.2,.3;-.1,.2,.4;.1,-.2,.2],{frame,frame,frame},
    [0.,1,0;0,0,1;1,0,0],time);
end LinkContactTests;
