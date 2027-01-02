// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation.Robotics;
package ContactDynamics "Surface and self contact for the coupled-joint floating-base plant"
  import Tree = Rumoca.LinearAlgebra.Sparse.TreeLDL;
  import Contact = Rumoca.Collision.PyramidalContact;
  import Geometry = Rumoca.MultiBodyLie.Geometry;
  import Constraints = Rumoca.Collision.UnilateralSolver;

  function quadraticDrives
    "Solve the unconstrained drive quadratics, then certify their torque bounds"
    input Real packed[:];
    input Real applied[:];
    input Integer starts[size(applied,1)+1];
    input Integer columns[size(packed,1)];
    input Integer massRow[size(packed,1)];
    input Real jacobian[:,size(applied,1)];
    input Real regularization[size(jacobian,1)];
    input Real reference[size(jacobian,1)];
    input Integer activeContacts;
    input Real driveLimit[:];
    input Real driveCompliance[size(driveLimit,1)];
    input Real driveRhs[size(driveLimit,1)];
    output Real acceleration[size(applied,1)];
    output Boolean accepted;
  protected
    Real effective[size(packed,1)];
    Real rhs[size(applied,1)];
    Real mass[size(applied,1),size(applied,1)];
    Real freeAcceleration[size(applied,1)];
    Integer diagonal;
  algorithm
    effective := packed;
    rhs := applied;
    for i in 1:size(driveLimit,1) loop
      if driveLimit[i] > 0 then
        diagonal := starts[i+7]-1;
        effective[diagonal] := effective[diagonal]+driveCompliance[i];
        rhs[i+6] := rhs[i+6]+driveRhs[i];
      end if;
    end for;
    (freeAcceleration,accepted) := Tree.solve(effective,rhs,starts,columns);
    acceleration := freeAcceleration;
    if accepted and activeContacts > 0 then
      mass := zeros(size(applied,1),size(applied,1));
      for slot in 1:size(packed,1) loop
        mass[massRow[slot],columns[slot]] := effective[slot];
        mass[columns[slot],massRow[slot]] := effective[slot];
      end for;
      (acceleration,accepted) := Constraints.solveAccelerationPrefix(
        mass,jacobian,regularization,reference,freeAcceleration,activeContacts,scaledTolerance=1e-13);
    end if;
    // The bounded drive objective agrees with this quadratic at its
    // stationary point if every drive torque stays within the bound.
    for i in 1:size(driveLimit,1) loop
      accepted := accepted and (driveLimit[i] <= 0 or
        abs(driveRhs[i]-driveCompliance[i]*acceleration[i+6]) <= driveLimit[i]);
    end for;
  end quadraticDrives;

  function acceleration "Resolve unilateral support and friction in independent coordinates"
    input Real packed[:];
    input Real free[:] "Free acceleration when supplied by the caller";
    input Integer starts[size(free,1)+1];
    input Integer columns[size(packed,1)];
    input Integer massRow[size(packed,1)];
    input Integer coordinate[:];
    input Real multiplier[size(coordinate,1)];
    input Integer treeParent[:];
    input Integer first[size(treeParent,1)];
    input Integer count[size(treeParent,1)];
    input Integer hinges[size(treeParent,1)];
    input Real bodyPosition[size(treeParent,1),3];
    input Real bodyRotation[size(treeParent,1),3,3];
    input Real jointAxis[size(treeParent,1)-1,3];
    input Real velocity[size(free,1)];
    input Real externalPoint[:,3];
    input Real externalNormal[size(externalPoint,1),3];
    input Real externalGap[size(externalPoint,1)];
    input Integer externalBody[size(externalPoint,1)];
    input Integer externalOther[size(externalPoint,1)] "Zero for terrain, or the opposing moving body";
    input Integer externalCount;
    input Real friction;
    input Real margin(unit="m") "Activate contact at this signed distance";
    input Real hingePosition[size(free,1)-6];
    input Real jointRange[size(free,1)-6,2];
    input Real step(unit="s") = 0 "Positive for a discrete velocity update";
    input Real driveLimit[:] = fill(0.0,0) "Empty for externally supplied drive effort";
    input Real driveTarget[size(driveLimit,1)] = zeros(size(driveLimit,1));
    input Real driveStiffness[size(driveLimit,1)] = zeros(size(driveLimit,1));
    input Real driveDamping[size(driveLimit,1)] = zeros(size(driveLimit,1));
    input Rumoca.Collision.ConvexPairs.ColliderData selfColliders =
      Rumoca.Collision.ConvexPairs.Colliders(
        body=fill(1,0),pair=fill(1,0,2),center=zeros(0,3),bound=zeros(0),sweep=zeros(0),vertices=zeros(0,1,3));
    input Real applied[:] = zeros(0) "Unconstrained effort before the inertia solve, when available";
    replaceable function scene = Rumoca.Simulation.Robotics.SurfaceContactQuery.useExternalInputs
      constrainedby Rumoca.Simulation.Robotics.SurfaceContactQuery.Query;
    input Boolean enableGeometryContact = true "Evaluate terrain and self-collision";
    input Boolean freeAvailable = true "Use the caller's free acceleration on fallback";
    replaceable function solveFree = Tree.solveChecked constrainedby Tree.SolveChecked;
    input Boolean fixedBase = false "Omit root columns for welded platforms";
    output Real acceleration[size(free,1)];
  protected
    Integer dofs = size(free,1);
    Integer capacity = 4*size(externalPoint,1)+size(hingePosition,1)+size(driveLimit,1);
    Real points[size(externalPoint,1),3];
    Real normals[size(externalPoint,1),3];
    Real gap[size(externalPoint,1)];
    Integer body[size(externalPoint,1)];
    Integer otherBody[size(externalPoint,1)];
    Integer active;
    Integer dimension = if friction > 0 then 3 else 1;
    Real mass[dofs,dofs];
    Real linear[3,size(coordinate,1)];
    Real angular[3,size(coordinate,1)];
    Real localJacobian[10,size(coordinate,1)];
    Real jacobian[capacity,dofs];
    Real diagonal[capacity];
    Real target[capacity];
    Real forceLimit[capacity];
    Real fallback[dofs];
    Real driveCompliance[size(driveLimit,1)];
    Real driveRhs[size(driveLimit,1)];
    Real lower[size(packed,1)];
    Real inverseDiagonal[dofs];
    Real response[dofs];
    Real rowTarget[10];
    Real rowSpeed[10];
    Real impedance;
    Real limitReference[1];
    Real lowGap;
    Real highGap;
    Real direction;
    Real limitGap;
    Integer index;
    Integer used;
    Integer total;
    Boolean accepted;
  algorithm
    total := 0;
    jacobian := zeros(capacity,dofs);
    diagonal := ones(capacity);
    target := zeros(capacity);
    forceLimit := zeros(capacity);
    if enableGeometryContact then
      (points,normals,gap,body,otherBody,active) := scene(selfColliders,bodyPosition,
        bodyRotation,externalPoint,externalNormal,externalGap,externalBody,externalOther,externalCount);
      if selfColliders.pairs > 0 then
        (points,normals,gap,body,otherBody,active) := Geometry.appendSelfContacts(selfColliders,
          bodyPosition,bodyRotation,active,points,normals,gap,body,otherBody);
      end if;
    else
      points := externalPoint;
      normals := externalNormal;
      gap := externalGap;
      body := externalBody;
      otherBody := externalOther;
      active := 0;
    end if;
    assert(active >= 0 and active <= size(points,1), "Invalid contact prefix");
    for i in 1:size(hingePosition,1) loop
      lowGap := hingePosition[i]-jointRange[i,1];
      highGap := jointRange[i,2]-hingePosition[i];
      limitGap := min(lowGap,highGap);
      if jointRange[i,1] < jointRange[i,2] and limitGap < 0.004 then
        direction := if lowGap <= highGap then 1 else -1;
        total := total + 1;
        jacobian[total,i+6] := direction;
        (limitReference,impedance) := Contact.referenceAcceleration(limitGap-0.004,
          {direction*velocity[i+6]},{0.004,1},{0.9,0.95,0.001,0.5,2},if step > 0 then step else 0.0005);
        target[total] := limitReference[1];
      end if;
    end for;
    for i in 1:size(points,1) loop
      if i <= active and gap[i] <= margin then
        (linear, angular) := Contact.relativePointJacobians(otherBody[i],body[i],size(coordinate,1),treeParent,
          first,count,hinges,bodyPosition,bodyRotation,bodyPosition[2:end,:],jointAxis,points[i,:]);
        (localJacobian, used) := Contact.rows(linear,angular,
          Rumoca.Collision.MeshPlane.contactFrame(normals[i,:]),{friction,friction,0,0,0},dimension);
        rowSpeed := zeros(10);
        for row in 1:4 loop
          if row <= used then
            for column in 1:size(coordinate,1) loop
              index := coordinate[column];
              jacobian[total+row,index] := if fixedBase and index<=6 then 0.0 else
                jacobian[total+row,index]+localJacobian[row,column]*multiplier[column];
            end for;
            rowSpeed[row] := jacobian[total+row,:]*velocity;
          end if;
        end for;
        (rowTarget,impedance) := Contact.referenceAcceleration(gap[i]-margin,
          rowSpeed,{0.02,1},{0.9,0.95,0.001,0.5,2},if step > 0 then step else 0.005);
        for row in 1:4 loop
          if row <= used then
            target[total+row] := rowTarget[row];
          end if;
        end for;
        total := total + used;
      end if;
    end for;
    if total > 0 then
      (lower,inverseDiagonal,accepted) := Tree.factor(packed,starts,columns);
      assert(accepted,"Expected a positive-definite reduced inertia");
      for row in 1:capacity loop
        if row <= total then
          response := Tree.solveFactored(lower,jacobian[row,:],inverseDiagonal,starts,columns);
          diagonal[row] := max(1e-12,0.055*(jacobian[row,:]*response));
        end if;
      end for;
    end if;
    for i in 1:size(driveLimit,1) loop
      driveCompliance[i] := step*(driveDamping[i]+step*driveStiffness[i]);
      driveRhs[i] := driveStiffness[i]*(driveTarget[i]-hingePosition[i])
        -(driveDamping[i]+step*driveStiffness[i])*velocity[i+6];
      assert(driveLimit[i] <= 0 or driveCompliance[i] > 0,
        "Implicit drives require a positive step and gain");
    end for;
    acceleration := free;
    accepted := false;
    if size(applied,1) == dofs and size(driveLimit,1) > 0 then
      (acceleration,accepted) := quadraticDrives(packed,applied,starts,columns,massRow,
        jacobian,diagonal,target,total,driveLimit,driveCompliance,driveRhs);
    end if;
    if accepted then
      return;
    end if;
    assert(freeAvailable or size(applied,1) == dofs,
      "Deferred free acceleration requires the applied effort");
    fallback := if freeAvailable then free else solveFree(packed,applied[1:dofs],starts,columns);
    if total == 0 and size(driveLimit,1) == 0 then
      acceleration := fallback;
      return;
    end if;
    mass := zeros(dofs,dofs);
    for slot in 1:size(packed,1) loop
      mass[massRow[slot],columns[slot]] := packed[slot];
      mass[columns[slot],massRow[slot]] := packed[slot];
    end for;
    for i in 1:size(driveLimit,1) loop
      if driveLimit[i] > 0 then
        total := total+1;
        jacobian[total,i+6] := 1;
        diagonal[total] := 1/driveCompliance[i];
        forceLimit[total] := driveLimit[i];
        // The bounded row evaluates PD torque at v+h*a and q+h*(v+h*a).
        target[total] := driveRhs[i]/driveCompliance[i];
      end if;
    end for;
    (acceleration,accepted) := Constraints.solveAccelerationPrefix(
      mass,jacobian,diagonal,target,fallback,total,compactCapacity=64,
      frictionLimit=forceLimit,scaledTolerance=1e-13);
  end acceleration;
  annotation(Documentation(info="<html>
<p>Use
<a href=\"modelica://Rumoca.Simulation.Robotics.ContactDynamics.acceleration\">acceleration</a>
to combine free motion, friction and unilateral supports in independent joint coordinates. The
contact margin is a signed distance in metres. Supply a positive step in seconds for a
discrete velocity update.</p>
</html>"));
end ContactDynamics;
