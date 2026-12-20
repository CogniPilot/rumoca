// SPDX-License-Identifier: Apache-2.0
within Rumoca.Systems.Humanoid.AgibotA3Ultra;
package ContactDynamics "Foot contact for the coupled-joint floating-base plant"
  import Tree = Rumoca.MultiBodyLie.TreeInertia;
  import Contact = Rumoca.Collision.PyramidalContact;

  function acceleration "Resolve unilateral support and friction in independent coordinates"
    input Real packed[:];
    input Real free[:];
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
    input Real points[:,3];
    input Real normals[size(points,1),3];
    input Real gap[size(points,1)];
    input Integer body[size(points,1)];
    input Integer otherBody[size(points,1)] "Zero for terrain, or the opposing moving body";
    input Integer active;
    input Real friction;
    input Real margin(unit="m") "Activate contact at this signed distance";
    input Real hingePosition[size(free,1)-6];
    input Real jointRange[size(free,1)-6,2];
    output Real acceleration[size(free,1)];
  protected
    Integer dofs = size(free,1);
    Integer capacity = 4*size(points,1)+size(hingePosition,1);
    Integer dimension = if friction > 0 then 3 else 1;
    Real mass[dofs,dofs];
    Real linear[3,size(coordinate,1)];
    Real angular[3,size(coordinate,1)];
    Real oppositeLinear[3,size(coordinate,1)];
    Real oppositeAngular[3,size(coordinate,1)];
    Real localJacobian[10,size(coordinate,1)];
    Real jacobian[capacity,dofs];
    Real diagonal[capacity];
    Real target[capacity];
    Real force[capacity];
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
          {direction*velocity[i+6]},{0.004,1},{0.9,0.95,0.001,0.5,2},0.0005);
        target[total] := limitReference[1];
      end if;
    end for;
    for i in 1:size(points,1) loop
      if i <= active and gap[i] <= margin then
        (linear, angular) := Contact.pointJacobians(body[i],size(coordinate,1),treeParent,
          first,count,hinges,bodyPosition,bodyRotation,bodyPosition[2:end,:],jointAxis,points[i,:]);
        if otherBody[i] > 0 then
          (oppositeLinear,oppositeAngular) := Contact.pointJacobians(otherBody[i],size(coordinate,1),treeParent,
            first,count,hinges,bodyPosition,bodyRotation,bodyPosition[2:end,:],jointAxis,points[i,:]);
          linear := linear-oppositeLinear;
          angular := angular-oppositeAngular;
        end if;
        (localJacobian, used) := Contact.rows(linear,angular,
          Rumoca.Collision.MeshPlane.contactFrame(normals[i,:]),{friction,friction,0,0,0},dimension);
        rowSpeed := zeros(10);
        for row in 1:4 loop
          if row <= used then
            for column in 1:size(coordinate,1) loop
              index := coordinate[column];
              jacobian[total+row,index] := jacobian[total+row,index]+localJacobian[row,column]*multiplier[column];
            end for;
            rowSpeed[row] := jacobian[total+row,:]*velocity;
          end if;
        end for;
        (rowTarget,impedance) := Contact.referenceAcceleration(gap[i]-margin,
          rowSpeed,{0.02,1},{0.9,0.95,0.001,0.5,2},0.005);
        for row in 1:4 loop
          if row <= used then
            target[total+row] := rowTarget[row];
          end if;
        end for;
        total := total + used;
      end if;
    end for;
    if total == 0 then
      acceleration := free;
      return;
    end if;
    mass := zeros(dofs,dofs);
    for slot in 1:size(packed,1) loop
      mass[massRow[slot],columns[slot]] := packed[slot];
      mass[columns[slot],massRow[slot]] := packed[slot];
    end for;
    (lower,inverseDiagonal,accepted) := Tree.factor(packed,starts,columns);
    assert(accepted,"Expected a positive-definite reduced inertia");
    for row in 1:capacity loop
      if row <= total then
        response := Tree.solveFactored(lower,jacobian[row,:],inverseDiagonal,starts,columns);
        diagonal[row] := max(1e-12,0.055*(jacobian[row,:]*response));
      end if;
    end for;
    (acceleration,force,accepted) := Rumoca.Collision.UnilateralSolver.solve(mass,jacobian,diagonal,
      target,free,tolerance=1e-10,maxIterations=24,scaledTolerance=1e-13);
  end acceleration;
end ContactDynamics;
