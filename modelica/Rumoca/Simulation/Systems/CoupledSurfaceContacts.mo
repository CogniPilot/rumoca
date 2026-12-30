// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation.Systems;
model CoupledSurfaceContacts "One constrained acceleration for a free body with multiple surface contacts"
  extends SurfaceContacts;
  input Real rotation[3,3] "Body to ENU";
  input Real inertia[6,6] "Spatial inertia about the centre of mass";
  input Real speed[6] "Angular then linear velocity, both in body coordinates";
  input Real freeAcceleration[6] "Body-coordinate derivatives from MultiBodyLie before contact";
  input Real axle[nProbes,3]=zeros(nProbes,3) "Wheel axes in body coordinates, zero for sliding probes";
  input Real friction[nProbes,2]=fill(0.6,nProbes,2) "Lateral and rolling coefficients, equal for sliding";
  parameter Real solverReference[2]={0.02,1};
  parameter Real solverImpedance[5]={0.9,0.95,0.001,0.5,2};
  parameter Real step(unit="s")=0.005 "Reference step for the compliance time constant guard";
  parameter Real margin(unit="m")=0;
  input Boolean enabled=true;
  output Real acceleration[6];
  output Real normalLoad[nProbes](each unit="N");
  output Real rollingSpeed[nProbes](each unit="m/s");

  function solve "Project active surface witnesses into the common pyramidal contact solver"
    import Contact=Rumoca.Collision.PyramidalContact;
    import Solver=Rumoca.Collision.UnilateralSolver;
    input Real witnesses[:,7];
    input Real rotation[3,3],inertia[6,6],speed[6],freeAcceleration[6];
    input Real axle[size(witnesses,1),3],friction[size(witnesses,1),2];
    input Real solverReference[2],solverImpedance[5],step,margin;
    input Boolean enabled;
    input Real supportVelocity[size(witnesses,1),3];
    output Real acceleration[6];
    output Real normalLoad[size(witnesses,1)];
    output Real rollingSpeed[size(witnesses,1)];
  protected
    Integer active,used,first[size(witnesses,1)];
    Real jacobian[4*size(witnesses,1),6],reference[4*size(witnesses,1)];
    Real regularization[4*size(witnesses,1)],force[4*size(witnesses,1)];
    Real basis[3,3],normal[3],arm[3],forward[3],length,pointSpeed[3],groundSpeed[3],bias[6];
    Real engagement;
    Real motion[6,6],rows[10,6],target[10],impedance,diagonal;
    Boolean converged;
  algorithm
    acceleration:=freeAcceleration;
    normalLoad:=zeros(size(witnesses,1));
    rollingSpeed:=zeros(size(witnesses,1));
    if not enabled or min(witnesses[:,1])>margin then
      return;
    end if;
    active:=0;
    first:=fill(0,size(witnesses,1));
    jacobian:=zeros(4*size(witnesses,1),6);
    reference:=zeros(4*size(witnesses,1));
    regularization:=ones(4*size(witnesses,1));
    for i in 1:size(witnesses,1) loop
      if witnesses[i,1]<=margin then
        // Fade the constraint to zero as its witness leaves the surface.
        // A hard on/off switch here makes grazing contacts chatter.
        engagement:=min(1,max(0,(margin-witnesses[i,1])/max(1e-9,solverImpedance[3])));
        engagement:=engagement*engagement*(3-2*engagement);
        normal:=transpose(rotation)*witnesses[i,2:4];
        arm:=transpose(rotation)*witnesses[i,5:7];
        motion:=Rumoca.MultiBodyLie.Math.motionTransform(identity(3),arm);
        pointSpeed:=motion[4:6,:]*speed;
        groundSpeed:=transpose(rotation)*supportVelocity[i,:];
        forward:=cross(axle[i,:],normal);
        length:=sqrt(forward*forward);
        if length>1e-8 then
          forward:=forward/length;
          basis:={normal,cross(normal,forward),-forward};
          rollingSpeed[i]:=(pointSpeed-groundSpeed)*forward*min(1,engagement*16);
        else
          basis:=Rumoca.Collision.MeshPlane.contactFrame(normal);
        end if;
        (rows,used):=Contact.rows(motion[4:6,:],motion[1:3,:],basis,
          {friction[i,1],friction[i,2],0,0,0},3);
        (target,impedance):=Contact.referenceAcceleration(witnesses[i,1]-margin,
          rows*(speed-cat(1,zeros(3),groundSpeed)),solverReference,solverImpedance,step);
        (diagonal,):=Contact.regularization(1/inertia[4,4],friction[i,1],3,1,
          max(1e-8,impedance*engagement));
        // MultiBodyLie differentiates velocity in the rotating body frame.
        bias:=cat(1,zeros(3),cross(speed[1:3],pointSpeed));
        first[i]:=active+1;
        for k in 1:4 loop
          jacobian[active+k,:]:=rows[k,:];
          reference[active+k]:=target[k]-rows[k,:]*bias;
          regularization[active+k]:=diagonal;
        end for;
        active:=active+used;
      end if;
    end for;
    (acceleration,force,converged,):=Solver.solveWithStatistics(
      inertia,jacobian,regularization,reference,freeAcceleration,activeRows=active,scaledTolerance=1e-13);
    assert(converged,"Free body contact solve did not converge");
    for i in 1:size(witnesses,1) loop
      if first[i]>0 then
        for k in 1:4 loop
          normalLoad[i]:=normalLoad[i]+force[first[i]+k-1];
        end for;
      end if;
    end for;
  end solve;

  function sampled "Re-evaluate signed distances and contact arms at an integrator substep"
    input Real planes[:,7] "Projected centre at zero gap, normal and support velocity at the last exchange";
    input Real probes[size(planes,1),3],radii[size(planes,1)];
    input Real position[3],rotation[3,3],inertia[6,6],speed[6],freeAcceleration[6];
    input Real elapsed,step;
    input Real solverReference[2]={0.02,1};
    input Real solverImpedance[5]={0.9,0.95,0.001,0.5,2};
    output Real acceleration[6];
  protected
    Real rows[size(planes,1),7],normal[3],arm[3],gap;
    Boolean contact;
  algorithm
    contact:=false;
    acceleration:=freeAcceleration;
    for i in 1:size(planes,1) loop
      normal:=planes[i,2:4];
      arm:=rotation*probes[i,:];
      gap:=(position+arm-elapsed*planes[i,5:7])*normal-planes[i,1];
      rows[i,:]:=cat(1,{gap},normal,arm-radii[i]*normal);
      contact:=contact or gap<0;
    end for;
    if contact then
      (acceleration,,):=solve(rows,rotation,inertia,speed,freeAcceleration,
        zeros(size(planes,1),3),fill(0.6,size(planes,1),2),solverReference,
        solverImpedance,step,0,true,planes[:,5:7]);
    end if;
  end sampled;
equation
  (acceleration,normalLoad,rollingSpeed)=solve(witnesses,rotation,inertia,speed,freeAcceleration,
    axle,friction,solverReference,solverImpedance,step,margin,enabled,supportVelocity);
  annotation(Documentation(info="<html>
<h4>Solving for one body</h4>
<p>Use this system when multiple contact points constrain the same free body. Supply spatial inertia about the centre of mass and the acceleration before contact. The six entries of <code>speed</code> give angular velocity first, then linear velocity, in body axes.</p>
<p>Specify a wheel axle in body axes for a rolling probe. Leave the axle zero for a sliding probe. The solver returns a single constrained acceleration for the body, along with normal load and rolling speed for each probe.</p>
</html>"));
end CoupledSurfaceContacts;
