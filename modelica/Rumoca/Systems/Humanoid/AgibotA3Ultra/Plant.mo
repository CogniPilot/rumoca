// SPDX-License-Identifier: Apache-2.0
within Rumoca.Systems.Humanoid.AgibotA3Ultra;
partial model Plant "Continuous floating-base dynamics with coupled finger joints"
  import Quat = Rumoca.LieGroups.SO3.Quat;
  import Tree = Rumoca.MultiBodyLie.TreeInertia;
  import Contact = Rumoca.Collision.PyramidalContact;

  parameter Geometry rig "Matching vendor geometry and coordinate mapping";
  final parameter Integer dofs = rig.joints + 6;
  final parameter Integer bodyCount = rig.bodies;
  parameter Real initialPosition[dofs+1] = rig.initialPosition;
  parameter Real initialVelocity[dofs] = zeros(dofs);
  parameter Boolean useCoupledContact = true annotation(Evaluate=true);
  parameter Real contactMargin(min=0,unit="m") = 0.003 "Activation distance for coupled contact";
  parameter Real contactStiffness(min=0,unit="N/m") = 20000 "Stiffness of the point penalty model";
  parameter Real contactDamping(min=0,unit="N.s/m") = 180;
  parameter Real friction(min=0) = 0.8;
  parameter Real slipSpeed(min=1e-6,unit="m/s") = 0.02;

  extends Rumoca.Simulation.Robotics.SurfaceContactInputs;
  input Integer contactOtherBody[contactCapacity] = fill(0,contactCapacity)
    "Zero for a static surface, or the opposing body of a self-contact";
  replaceable function solveInertia = Tree.solveChecked constrainedby Tree.SolveChecked
    "Selected sparse inertia solver";

  input Real effort[dofs] = zeros(dofs)
    "World force, local base torque, and independent joint torques";
  input Real gravity[3](each unit="m/s2") = {0,0,-9.80665};
  output Real position[dofs+1](start=initialPosition, each fixed=true)
    "World translation, body-to-world quaternion, and independent angles";
  output Real velocity[dofs](start=initialVelocity, each fixed=true);
  output Real acceleration[dofs];
  output Real bodyPosition[bodyCount,3];
  output Real bodyRotation[bodyCount,3,3];

protected
  final parameter Integer fullDofs = bodyCount + 5;
  final parameter Integer parent[fullDofs] = Tree.coordinateParents(rig.parent);
  final parameter Integer rowStart[fullDofs+1] = Tree.rowStarts(parent);
  final parameter Integer row[rig.physicalEntries] = Tree.rowIndices(rowStart,rig.physicalEntries);
  final parameter Integer column[rig.physicalEntries] = Tree.columnIndices(
    parent, rig.physicalEntries, rowStart);
  final parameter Integer firstDof[bodyCount] = {if i == 1 then 1 else i+5 for i in 1:bodyCount};
  final parameter Integer dofCount[bodyCount] = {if i == 1 then 6 else 1 for i in 1:bodyCount};
  final parameter Integer hinge[bodyCount] = {i-1 for i in 1:bodyCount};
  Real jointPosition[bodyCount-1];
  Real jointAxis[bodyCount-1,3];
  Real fullVelocity[fullDofs];
  Real mass[rig.physicalEntries];
  Real bias[fullDofs];

  function validProjection "Check the imported mapping of every packed inertia entry"
    input Integer sourceRow[:];
    input Integer sourceColumn[size(sourceRow,1)];
    input Integer coord[:];
    input Integer targetStart[:];
    input Integer targetColumn[:];
    input Integer slot[size(sourceColumn,1)];
    input Real multiplicity[size(sourceColumn,1)];
    output Boolean valid;
  protected
    Integer row;
    Integer columnIndex;
    Integer target;
    Integer j;
    Integer i;
  algorithm
    valid := false;
    for source in 1:size(sourceColumn,1) loop
      i := sourceRow[source];
      j := sourceColumn[source];
      row := max(coord[i],coord[j]);
      columnIndex := min(coord[i],coord[j]);
      target := slot[source];
      if target < targetStart[row] or target >= targetStart[row+1]
          or target < 1 or target > size(targetColumn,1) then
        return;
      end if;
      if targetColumn[target] <> columnIndex
          or multiplicity[source] <> (if i <> j and row == columnIndex then 2 else 1) then
        return;
      end if;
    end for;
    valid := true;
  end validProjection;

  function reducedDynamics "Project the packed inertia and generalized efforts to independent coordinates"
    input Real matrix[:];
    input Real fullEffort[:];
    input Integer sourceRow[size(matrix,1)];
    input Integer sourceColumn[size(matrix,1)];
    input Integer coord[size(fullEffort,1)];
    input Real scale[size(fullEffort,1)];
    input Integer slot[size(matrix,1)];
    input Real multiplicity[size(matrix,1)];
    input Integer dofs;
    input Integer entries;
    output Real packed[entries];
    output Real rhs[dofs];
  protected
    Real entry;
  algorithm
    packed := zeros(entries);
    rhs := zeros(dofs);
    for i in 1:size(fullEffort,1) loop
      rhs[coord[i]] := rhs[coord[i]] + scale[i]*fullEffort[i];
    end for;
    for source in 1:size(matrix,1) loop
      entry := scale[sourceRow[source]]*matrix[source]*scale[sourceColumn[source]];
      packed[slot[source]] := packed[slot[source]] + multiplicity[source]*entry;
    end for;
  end reducedDynamics;

  function contactEffort "Pull compliant terrain and scene forces back to the full coordinates"
    input Real speed[:];
    input Integer parent[:];
    input Integer firstDof[size(parent,1)];
    input Integer dofCount[size(parent,1)];
    input Integer hinge[size(parent,1)];
    input Real bodyPosition[size(parent,1),3];
    input Real bodyRotation[size(parent,1),3,3];
    input Real axis[size(parent,1)-1,3];
    input Real points[:,3];
    input Real normals[size(points,1),3];
    input Real gaps[size(points,1)];
    input Integer bodies[size(points,1)];
    input Integer count;
    input Real stiffness;
    input Real damping;
    input Real friction;
    input Real slipSpeed;
    output Real force[size(speed,1)];
  protected
    Real linear[3,size(speed,1)];
    Real angular[3,size(speed,1)];
    Real normal[3];
    Real pointSpeed[3];
    Real tangentSpeed[3];
    Real normalSpeed;
    Real normalForce;
  algorithm
    force := zeros(size(speed,1));
    for i in 1:size(points,1) loop
      if i > count then
        break;
      end if;
      if gaps[i] <= 0 then
        normal := normals[i,:];
        (linear, angular) := Contact.pointJacobians(bodies[i], size(speed,1),
          parent, firstDof, dofCount, hinge, bodyPosition, bodyRotation, bodyPosition[2:end,:],
          axis, points[i,:]);
        pointSpeed := linear*speed;
        normalSpeed := normal*pointSpeed;
        tangentSpeed := pointSpeed-normalSpeed*normal;
        normalForce := max(0,-stiffness*gaps[i]-damping*normalSpeed);
        force := force + transpose(linear)*(normalForce*normal
          - friction*normalForce*tangentSpeed/sqrt(tangentSpeed*tangentSpeed+slipSpeed^2));
      end if;
    end for;
  end contactEffort;

  Real fullEffort[fullDofs];
  Real reducedEffort[dofs];
  Real packed[rig.entries];
  Real freeAcceleration[dofs];
  Real solvedPoint[contactCapacity,3];
  Real solvedNormal[contactCapacity,3];
  Real solvedGap[contactCapacity];
  Integer solvedBody[contactCapacity];
  Integer solvedOther[contactCapacity];
  Integer solvedContactCount;
initial equation
  assert(validProjection(row,column,rig.coordinate,rig.rowStart,rig.column,rig.targetSlot,rig.multiplicity),
    "Reduced inertia mapping does not preserve the physical ancestry pattern");

equation
  der(position) = cat(1, velocity[1:3], Quat.kinematics(position[4:7],velocity[4:6]), velocity[7:dofs]);
  der(velocity) = acceleration;
  fullVelocity = {rig.multiplier[i]*velocity[rig.coordinate[i]] for i in 1:fullDofs};
  jointPosition = {rig.multiplier[i+6]*position[rig.coordinate[i+6]+1] + rig.angleOffset[i]
    for i in 1:bodyCount-1};
  (bodyPosition, bodyRotation) = Rumoca.MultiBodyLie.Math.revoluteTreePose(
    rig.parent, rig.offset, rig.mount, rig.axis, jointPosition, position[1:3],
    Quat.to_DCM(Quat.normalize(position[4:7])));
  jointAxis = {bodyRotation[i+1,:,:]*rig.axis[i,:] for i in 1:bodyCount-1};
  (mass,bias) = Rumoca.MultiBodyLie.CenterOfMassFrame.packedMassAndBias(
    rig.parent, bodyPosition, bodyRotation, jointAxis, rig.inertia, rig.armature, fullVelocity,
    gravity, row, column);
  fullEffort = (if useCoupledContact then zeros(fullDofs) else contactEffort(fullVelocity, rig.parent, firstDof, dofCount, hinge,
    bodyPosition, bodyRotation, jointAxis, contactPoint, contactNormal, contactGap,
    contactBody, activeContacts, contactStiffness, contactDamping, friction, slipSpeed))
    - bias - cat(1,zeros(6),rig.damping .* fullVelocity[7:fullDofs]);
  (packed,reducedEffort) = reducedDynamics(
    mass, fullEffort, row, column, rig.coordinate, rig.multiplier, rig.targetSlot, rig.multiplicity,
    dofs, rig.entries);
  freeAcceleration = solveInertia(packed,effort+reducedEffort,rig.rowStart,rig.column);
  if useCoupledContact and rig.selfColliders.pairs > 0 then
    (solvedPoint,solvedNormal,solvedGap,solvedBody,solvedOther,solvedContactCount) =
      Rumoca.MultiBodyLie.Geometry.appendSelfContacts(rig.selfColliders,bodyPosition,bodyRotation,
        activeContacts,contactPoint,contactNormal,contactGap,contactBody,contactOtherBody);
  else
    solvedPoint = contactPoint;
    solvedNormal = contactNormal;
    solvedGap = contactGap;
    solvedBody = contactBody;
    solvedOther = contactOtherBody;
    solvedContactCount = activeContacts;
  end if;
  acceleration = if useCoupledContact then ContactDynamics.acceleration(
    packed,freeAcceleration,rig.rowStart,rig.column,Tree.rowIndices(rig.rowStart,rig.entries),
    rig.coordinate,rig.multiplier,rig.parent,firstDof,dofCount,hinge,bodyPosition,bodyRotation,
    jointAxis,velocity,solvedPoint,solvedNormal,solvedGap,solvedBody,solvedOther,solvedContactCount,
    friction,contactMargin,position[8:dofs+1],rig.jointRange)
    else freeAcceleration;

  annotation(Documentation(info="<html><p>The root and independent joint coordinates
remain continuous. Mimic joints use the affine URDF mapping for pose and motion,
with generalized forces and inertia projected into independent coordinates.
The world provides contact witnesses. The default bilateral tree dynamics
and unilateral friction pyramids share the same reduced inertia. Connect a separate controller to <code>effort</code>.</p></html>"));
end Plant;
