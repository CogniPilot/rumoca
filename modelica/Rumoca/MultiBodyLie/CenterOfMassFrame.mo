// SPDX-License-Identifier: Apache-2.0
within Rumoca.MultiBodyLie;
package CenterOfMassFrame "Rigid-tree dynamics in a shared world-oriented frame"
  function massAndBias "Compute CRBA mass and RNEA bias in the tree centre-of-mass frame"
    input Integer parent[:] "Parent-first tree with a free root and one revolute joint per other body";
    input Real position[size(parent,1),3] "World position of each body origin and joint anchor";
    input Real rotation[size(parent,1),3,3] "Rotation from each body frame to the world frame";
    input Real axis[size(parent,1)-1,3] "Joint axes expressed in world coordinates";
    input Real spatialInertia[size(parent,1),6,6] "Physical spatial inertia at each body origin in body coordinates";
    input Real armature[size(parent,1)-1];
    input Real speed[size(parent,1)+5] "World-linear root speed, body-angular root speed, then joint speeds";
    input Real gravity[3];
    output Real massMatrix[size(speed,1),size(speed,1)];
    output Real bias[size(speed,1)];
  protected
    Integer n = size(parent,1);
    Real subspace[size(speed,1),6];
    Real composite[size(parent,1),10];
    Real wrench[size(parent,1),6];
    Real momentum[6];
    Integer ancestor;
    Integer body;
  algorithm
    (subspace, composite, wrench) := prepareDynamics(
      parent, position, rotation, axis, spatialInertia, armature, speed, gravity);
    massMatrix := zeros(n+5,n+5);
    for i in 1:(n+5) loop
      body := max(1,i-5);
      bias[i] := subspace[i,:]*wrench[body,:];
      momentum := inertiaProduct(composite[body,:],subspace[i,:]);
      massMatrix[i,i] := subspace[i,:]*momentum + (if i > 6 then armature[i-6] else 0);
      ancestor := body;
      if i > 6 then
        for depth in 1:n loop
          ancestor := parent[ancestor];
          if ancestor == 1 then
            break;
          end if;
          massMatrix[i,ancestor+5] := subspace[ancestor+5,:]*momentum;
          massMatrix[ancestor+5,i] := massMatrix[i,ancestor+5];
        end for;
      end if;
      for j in 1:min(6,i-1) loop
        massMatrix[i,j] := subspace[j,:]*momentum;
        massMatrix[j,i] := massMatrix[i,j];
      end for;
    end for;
    annotation(Documentation(info="<html>
<p>Computes the generalized inertia and bias for a free-root revolute tree
with the composite rigid-body and recursive Newton-Euler algorithms described
by <a href=\"https://doi.org/10.1007/978-1-4899-7560-7\">Featherstone</a>.</p>
<p>Following <a href=\"https://mujoco.readthedocs.io/en/3.9.0/APIreference/APItypes.html#c-frame-variables\">MuJoCo's c-frame convention</a>,
the spatial quantities use world-aligned axes at the tree centre of mass.
With the same reference point for every body, the inward passes add child
inertias and wrenches directly. Computing offsets relative to the root
keeps the arithmetic local even when the robot is far from the world origin.
The output uses the coordinate order and frames of <code>speed</code>.</p>
</html>"));
  end massAndBias;

  function packedMassAndBias "Compute tree inertia directly in lower-triangle ancestry storage"
    input Integer parent[:] "Parent-first tree with a free root and one revolute joint per other body";
    input Real position[size(parent,1),3] "World position of each body origin and joint anchor";
    input Real rotation[size(parent,1),3,3] "Rotation from each body frame to the world frame";
    input Real axis[size(parent,1)-1,3] "Joint axes expressed in world coordinates";
    input Real spatialInertia[size(parent,1),6,6] "Physical spatial inertia at each body origin in body coordinates";
    input Real armature[size(parent,1)-1];
    input Real speed[size(parent,1)+5] "World-linear root speed, body-angular root speed, then joint speeds";
    input Real gravity[3];
    input Integer row[:] "Row indices issued by TreeLDL.rowIndices";
    input Integer column[size(row,1)] "Column indices issued by TreeLDL.columnIndices";
    output Real packed[size(column,1)];
    output Real bias[size(speed,1)];
  protected
    Real subspace[size(speed,1),6];
    Real composite[size(parent,1),10];
    Real wrench[size(parent,1),6];
    Real momentum[size(speed,1),6];
  algorithm
    (subspace, composite, wrench) := prepareDynamics(
      parent, position, rotation, axis, spatialInertia, armature, speed, gravity);
    bias := {subspace[i,:]*wrench[max(1,i-5),:] for i in 1:size(speed,1)};
    momentum := coordinateMomentum(composite,subspace);
    packed := packedEntries(subspace,momentum,armature,row,column);
    annotation(Documentation(info="<html>
<p>Uses the coordinate ancestry pattern derived from <code>parent</code>.
The generalized inertia is produced in packed storage, so a sparse
solver can consume it without allocating a dense matrix.</p>
</html>"));
  end packedMassAndBias;

protected
  function coordinateMomentum "Apply each body's composite inertia to its coordinate motion"
    input Real composite[:,10];
    input Real subspace[size(composite,1)+5,6];
    output Real momentum[size(subspace,1),6];
  algorithm
    momentum := {inertiaProduct(composite[max(1,i-5),:],subspace[i,:]) for i in 1:size(subspace,1)};
  end coordinateMomentum;

  function packedEntries "Project composite momentum onto the stored coordinate pairs"
    input Real subspace[:,6];
    input Real momentum[size(subspace,1),6];
    input Real armature[size(subspace,1)-6];
    input Integer row[:];
    input Integer column[size(row,1)];
    output Real packed[size(row,1)];
  algorithm
    packed := {if column[k] == row[k] then subspace[row[k],:]*momentum[row[k],:]
      + (if row[k] > 6 then armature[row[k]-6] else 0)
      else subspace[column[k],:]*momentum[row[k],:] for k in 1:size(row,1)};
  end packedEntries;

  function prepareDynamics "Shared frame and accumulation for inertia projections"
    input Integer parent[:] "Parent-first tree with a free root and one revolute joint per other body";
    input Real position[size(parent,1),3] "World position of each body origin and joint anchor";
    input Real rotation[size(parent,1),3,3] "Rotation from each body frame to the world frame";
    input Real axis[size(parent,1)-1,3] "Joint axes expressed in world coordinates";
    input Real spatialInertia[size(parent,1),6,6] "Physical spatial inertia at each body origin in body coordinates";
    input Real armature[size(parent,1)-1];
    input Real speed[size(parent,1)+5] "World-linear root speed, body-angular root speed, then joint speeds";
    input Real gravity[3];
    output Real subspace[size(speed,1),6];
    output Real composite[size(parent,1),10];
    output Real wrench[size(parent,1),6];
  protected
    Integer n = size(parent,1);
    Real relativePosition[size(parent,1),3] "Body origins measured from the root origin, in world axes";
    Real centre[size(parent,1),3] "Body centres of mass measured from the root origin, in world axes";
    Real bodyMass[size(parent,1)];
    Real reference[3];
    Real totalMass;
    Real localCentre[size(parent,1),3];
    Real inertias[size(parent,1),10];
    Real velocity[size(parent,1),6];
    Real biasAcceleration[size(parent,1),6];
    Real direction[3];
    Real axisSquared;
    Real angular[3];
    Real linear[3];
    Real momentum[6];
    Integer parentBody;
  algorithm
    assert(n >= 1 and parent[1] == 0, "Expected a floating root");
    localCentre := zeros(n,3);
    relativePosition := zeros(n,3);
    centre := zeros(n,3);
    bodyMass := zeros(n);
    subspace := zeros(n+5,6);
    velocity := zeros(n,6);
    biasAcceleration := zeros(n,6);
    wrench := zeros(n,6);
    for i in 1:n loop
      bodyMass[i] := spatialInertia[i,4,4];
      assert(bodyMass[i] >= 0, "Body mass must be nonnegative");
      localCentre[i,:] := if bodyMass[i] > 0 then
        {spatialInertia[i,3,5],spatialInertia[i,1,6],spatialInertia[i,2,4]} / bodyMass[i] else zeros(3);
      relativePosition[i,:] := position[i,:]-position[1,:];
      centre[i,:] := relativePosition[i,:]+rotation[i,:,:]*localCentre[i,:];
    end for;
    totalMass := sum(bodyMass);
    reference := if totalMass > 0 then (transpose(centre)*bodyMass)/totalMass else zeros(3);
    inertias := bodyInertiasAtReference(spatialInertia, rotation, localCentre, centre, bodyMass, reference);

    // Each generalized motion is represented at the same reference point.
    subspace[1:3,:] := cat(2,zeros(3,3),identity(3));
    for i in 1:3 loop
      direction := rotation[1,:,i];
      subspace[3+i,:] := cat(1,direction,cross(direction,reference));
    end for;
    for i in 2:n loop
      axisSquared := axis[i-1,:] * axis[i-1,:];
      assert(axisSquared > 0, "Joint axis must be nonzero");
      assert(armature[i-1] >= 0, "Joint armature must be nonnegative");
      direction := axis[i-1,:] / sqrt(axisSquared);
      subspace[i+5,:] := cat(1,direction,cross(direction,reference-relativePosition[i,:]));
    end for;

    velocity[1,:] := cat(1, zeros(3), speed[1:3]) + transpose(subspace[4:6,:])*speed[4:6];
    biasAcceleration[1,:] := cat(1,zeros(3),cross(speed[1:3],velocity[1,1:3])-gravity);
    for i in 2:n loop
      parentBody := parent[i];
      assert(parentBody >= 1 and parentBody < i, "Expected parent-first ordering");
      angular := velocity[parentBody,1:3];
      linear := velocity[parentBody,4:6];
      biasAcceleration[i,:] := biasAcceleration[parentBody,:] + speed[i+5] * cat(1,
        cross(angular,subspace[i+5,1:3]),
        cross(angular,subspace[i+5,4:6])+cross(linear,subspace[i+5,1:3]));
      velocity[i,:] := velocity[parentBody,:]+speed[i+5]*subspace[i+5,:];
    end for;
    for i in 1:n loop
      angular := velocity[i,1:3];
      linear := velocity[i,4:6];
      momentum := inertiaProduct(inertias[i,:],velocity[i,:]);
      wrench[i,:] := inertiaProduct(inertias[i,:],biasAcceleration[i,:])
        + cat(1,cross(angular,momentum[1:3])+cross(linear,momentum[4:6]),cross(angular,momentum[4:6]));
    end for;
    // The reference frame is shared, so the inward sums need no edge transforms.
    composite := inertias;
    for i in n:-1:2 loop
      parentBody := parent[i];
      wrench[parentBody,:] := wrench[parentBody,:]+wrench[i,:];
      composite[parentBody,:] := composite[parentBody,:]+composite[i,:];
    end for;

  end prepareDynamics;

  function bodyInertiasAtReference "Transform each body's inertia to the shared reference point"
    input Real spatialInertia[:,6,6];
    input Real rotation[size(spatialInertia,1),3,3];
    input Real localCentre[size(spatialInertia,1),3];
    input Real centre[size(spatialInertia,1),3];
    input Real mass[size(spatialInertia,1)];
    input Real reference[3];
    output Real inertia[size(spatialInertia,1),10];
  algorithm
    inertia := {bodyInertiaAtReference(spatialInertia[i,:,:], rotation[i,:,:],
      localCentre[i,:], centre[i,:] - reference, mass[i]) for i in 1:size(spatialInertia,1)};
  end bodyInertiasAtReference;

  function bodyInertiaAtReference "Pack one spatial inertia at the shared point in world axes"
    input Real spatialInertia[6,6];
    input Real rotation[3,3];
    input Real localCentre[3];
    input Real offset[3];
    input Real mass;
    output Real inertia[10];
  protected
    Real localSkew[3,3];
    Real centred[3,3];
    Real rotatedInertia[3,3];
    Real weightedOffset[3];
    Real squaredTerms[3];
  algorithm
    localSkew := Math.skew(localCentre);
    centred := spatialInertia[1:3,1:3] - mass * (localSkew * transpose(localSkew));
    rotatedInertia := rotation * centred;
    weightedOffset := mass * offset;
    squaredTerms := weightedOffset .* offset;
    inertia := cat(1, {
      rotatedInertia[1,:] * rotation[1,:] + (squaredTerms[2] + squaredTerms[3]),
      rotatedInertia[2,:] * rotation[2,:] + (squaredTerms[1] + squaredTerms[3]),
      rotatedInertia[3,:] * rotation[3,:] + (squaredTerms[1] + squaredTerms[2]),
      rotatedInertia[1,:] * rotation[2,:] - weightedOffset[1] * offset[2],
      rotatedInertia[1,:] * rotation[3,:] - weightedOffset[1] * offset[3],
      rotatedInertia[2,:] * rotation[3,:] - weightedOffset[2] * offset[3]},
      weightedOffset, {mass});
  end bodyInertiaAtReference;

  // Packed multiplication order adapted from MuJoCo's mju_mulInertVec.
  // Copyright 2021 DeepMind Technologies Limited, Apache-2.0.
  // https://github.com/google-deepmind/mujoco/blob/3.11.0/src/engine/engine_util_spatial.c
  function inertiaProduct
    input Real inertia[10] "Rotational diagonal, xy/xz/yz, first moment, then mass";
    input Real velocity[6];
    output Real force[6];
  algorithm
    force := {
      inertia[1] * velocity[1] + inertia[4] * velocity[2] + inertia[5] * velocity[3]
        - inertia[9] * velocity[5] + inertia[8] * velocity[6],
      inertia[4] * velocity[1] + inertia[2] * velocity[2] + inertia[6] * velocity[3]
        + inertia[9] * velocity[4] - inertia[7] * velocity[6],
      inertia[5] * velocity[1] + inertia[6] * velocity[2] + inertia[3] * velocity[3]
        - inertia[8] * velocity[4] + inertia[7] * velocity[5],
      inertia[9] * velocity[2] - inertia[8] * velocity[3] + inertia[10] * velocity[4],
      inertia[7] * velocity[3] - inertia[9] * velocity[1] + inertia[10] * velocity[5],
      inertia[8] * velocity[1] - inertia[7] * velocity[2] + inertia[10] * velocity[6]};
  end inertiaProduct;
  annotation(Documentation(info="<html>
<p>Compute the mass matrix and bias of a floating tree of revolute joints. Supply body
origins and joint axes in world coordinates, rotations from body to world, and spatial
inertias at the body origins in local coordinates.</p>
<p>Order speeds as world linear velocity, body angular velocity, then joint rates. Choose
<a href=\"modelica://Rumoca.MultiBodyLie.CenterOfMassFrame.massAndBias\">massAndBias</a>
for a dense matrix or
<a href=\"modelica://Rumoca.MultiBodyLie.CenterOfMassFrame.packedMassAndBias\">packedMassAndBias</a>
for packed storage.</p>
</html>"));
end CenterOfMassFrame;
