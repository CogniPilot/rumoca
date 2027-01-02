// SPDX-License-Identifier: Apache-2.0
// Reference weights and scalar joint-limit rows adapted to Modelica from MuJoCo 3.11.0.
// Copyright 2021 DeepMind Technologies Limited
within Rumoca.Collision;
package PyramidalContact "Constraint rows for point contacts between articulated bodies"
  function pointJacobians
    "Linear and angular velocity Jacobians at a world-space point on a hinge tree"
    input Integer body "One-based body index";
    input Integer dofs;
    input Integer parent[:] "Zero at the world node, with parents preceding their children";
    input Integer firstDof[size(parent, 1)] "One-based first velocity coordinate of each joint";
    input Integer dofCount[size(parent, 1)] "Zero for fixed, one for hinge, six for free";
    input Integer joint[size(parent, 1)] "Index into the hinge anchors and axes";
    input Real bodyPosition[size(parent, 1), 3];
    input Real bodyRotation[size(parent, 1), 3, 3] "Body to world";
    input Real jointAnchor[:, 3];
    input Real jointAxis[size(jointAnchor, 1), 3] "Hinge axes in world coordinates";
    input Real point[3];
    output Real linear[3, dofs];
    output Real angular[3, dofs];
  protected
    Integer currentBody;
    Integer start;
    Real displacement[3];
    Real direction[3];
  algorithm
    linear := zeros(3, dofs);
    angular := zeros(3, dofs);
    currentBody := body;
    for depth in 1:size(parent, 1) loop
      if currentBody == 0 then
        break;
      end if;
      start := firstDof[currentBody];
      if dofCount[currentBody] == 6 then
        displacement := point - bodyPosition[currentBody, :];
        for axis in 1:3 loop
          linear[axis, start + axis - 1] := 1;
          direction := bodyRotation[currentBody, :, axis];
          linear[:, start + 2 + axis] := cross(direction, displacement);
          angular[:, start + 2 + axis] := direction;
        end for;
      elseif dofCount[currentBody] == 1 then
        direction := jointAxis[joint[currentBody], :];
        linear[:, start] := cross(direction, point - jointAnchor[joint[currentBody], :]);
        angular[:, start] := direction;
      else
        assert(dofCount[currentBody] == 0, "Point Jacobian requires fixed, hinge or free joints");
      end if;
      currentBody := parent[currentBody];
    end for;
  end pointJacobians;

  function relativePointJacobians
    "Linear and angular point Jacobians of the second contact body relative to the first"
    input Integer first "One-based body index, or zero for the fixed world";
    input Integer second "One-based body index";
    input Integer dofs;
    input Integer parent[:];
    input Integer firstDof[size(parent, 1)];
    input Integer dofCount[size(parent, 1)];
    input Integer joint[size(parent, 1)];
    input Real bodyPosition[size(parent, 1), 3];
    input Real bodyRotation[size(parent, 1), 3, 3];
    input Real jointAnchor[:, 3];
    input Real jointAxis[size(jointAnchor, 1), 3];
    input Real point[3];
    output Real linear[3, dofs];
    output Real angular[3, dofs];
  protected
    Real firstLinear[3, dofs];
    Real firstAngular[3, dofs];
  algorithm
    (linear, angular) := pointJacobians(second, dofs, parent, firstDof, dofCount,
      joint, bodyPosition, bodyRotation, jointAnchor, jointAxis, point);
    if first > 0 then
      if parent[first] <> 0 or dofCount[first] <> 0 then
        (firstLinear, firstAngular) := pointJacobians(first, dofs, parent, firstDof,
          dofCount, joint, bodyPosition, bodyRotation, jointAnchor, jointAxis, point);
        linear := linear - firstLinear;
        angular := angular - firstAngular;
      end if;
    end if;
  end relativePointJacobians;

  function restInverseWeights "Constraint weights of a floating hinge tree at its reference configuration"
    input Real inverseMass[:,size(inverseMass,1)];
    input Integer parent[:];
    input Integer firstDof[size(parent,1)];
    input Integer dofCount[size(parent,1)];
    input Integer joint[size(parent,1)];
    input Real bodyPosition[size(parent,1),3];
    input Real bodyRotation[size(parent,1),3,3];
    input Real worldCom[size(parent,1),3];
    input Real jointAnchor[:,3];
    input Real jointAxis[size(jointAnchor,1),3];
    output Real bodyWeight[size(parent,1),2] "Mean linear and angular inverse inertia at each centre of mass";
    output Real jointWeight[size(inverseMass,1)];
  protected
    Real linear[3,size(inverseMass,1)];
    Real angular[3,size(inverseMass,1)];
    Integer start;
    Real meanInverse;
  algorithm
    // MuJoCo 3.11.0, set0 in engine_setconst.c (Apache-2.0).
    // Copyright 2021 DeepMind Technologies Limited.
    for i in 1:size(inverseMass,1) loop
      jointWeight[i] := inverseMass[i,i];
    end for;
    bodyWeight := zeros(size(parent,1),2);
    for body in 1:size(parent,1) loop
      (linear,angular) := pointJacobians(body,size(inverseMass,1),parent,firstDof,dofCount,
        joint,bodyPosition,bodyRotation,jointAnchor,jointAxis,worldCom[body,:]);
      for axis in 1:3 loop
        bodyWeight[body,1] := bodyWeight[body,1] + linear[axis,:]*(inverseMass*linear[axis,:])/3;
        bodyWeight[body,2] := bodyWeight[body,2] + angular[axis,:]*(inverseMass*angular[axis,:])/3;
      end for;
      if dofCount[body] == 6 then
        start := firstDof[body];
        for groupIndex in 0:1 loop
          meanInverse := sum(inverseMass[start+3*groupIndex+k,start+3*groupIndex+k] for k in 0:2)/3;
          for k in 0:2 loop
            jointWeight[start+3*groupIndex+k] := meanInverse;
          end for;
        end for;
      end if;
    end for;
    annotation(Documentation(info="<html><p>For each linear and angular
    centre-of-mass Jacobian J, the body weight is one third of the trace
    of J M<sup>-1</sup> J<sup>T</sup>. Scalar joint weights use the corresponding
    diagonal of the inverse mass matrix. The three translations and the
    three rotations of a floating joint each share their group mean.
    Evaluate these weights with the mass matrix and body frames at the same
    reference pose. See <a href='https://github.com/google-deepmind/mujoco/blob/b85fdca54f0e0038b804af146a0b4e94199e00d0/src/engine/engine_setconst.c'>MuJoCo's reference-configuration calculation</a>.</p></html>"));
  end restInverseWeights;

  function rows
    "Project relative point and angular velocities onto the edges of a friction pyramid"
    input Real linear[3, :] "Relative linear Jacobian, second body minus first";
    input Real angular[3, size(linear, 2)] "Relative angular Jacobian, second body minus first";
    input Real basis[3, 3] "World-space normal, then the two tangents, as rows";
    input Real friction[5];
    input Integer dimension "Contact dimension of 1, 3, 4 or 6";
    output Real jacobian[10, size(linear, 2)] "Unused rows are zero";
    output Integer rowCount;
  protected
    Real normal[size(linear, 2)];
    Real tangent[size(linear, 2)];
  algorithm
    assert(dimension == 1 or dimension == 3 or dimension == 4 or dimension == 6, "Invalid point-contact dimension");
    jacobian := zeros(10, size(linear, 2));
    for j in 1:size(linear, 2) loop
      normal[j] := basis[1, :] * linear[:, j];
    end for;
    if dimension == 1 then
      jacobian[1, :] := normal;
      rowCount := 1;
    else
      rowCount := 2 * (dimension - 1);
      for direction in 1:dimension - 1 loop
        for j in 1:size(linear, 2) loop
          tangent[j] := if direction <= 2 then basis[direction + 1, :] * linear[:, j]
            else basis[direction - 2, :] * angular[:, j];
        end for;
        jacobian[2 * direction - 1, :] := normal + friction[direction] * tangent;
        jacobian[2 * direction, :] := normal - friction[direction] * tangent;
      end for;
    end if;
    annotation(Documentation(info="<html>
<p>The row pairs represent nonnegative forces on opposite tangential edges
of the pyramidal cone. The rotation terms support twisting and rolling
friction. See the <a href='https://mujoco.readthedocs.io/en/3.11.0/computation/index.html#friction-cones'>MuJoCo friction-cone formulation</a>.</p>
</html>"));
  end rows;

  function referenceAcceleration
    "Reference acceleration and impedance of compliant constraint rows"
    input Real gap(unit = "m") "Signed separation minus contact margin";
    input Real velocity[:] "Signed velocity of each pyramid row";
    input Real solverReference[2] "Time constant and damping ratio, or negative stiffness and damping";
    input Real solverImpedance[5] "Endpoint impedances, width, midpoint and power";
    input Real step(unit = "s");
    input Boolean referenceSafety = true;
    output Real reference[size(velocity, 1)];
    output Real impedance;
  protected
    Real closeImpedance;
    Real deepImpedance;
    Real width;
    Real midpoint;
    Real power;
    Real position;
    Real blend;
    Real timeConstant;
    Real stiffness;
    Real damping;
  algorithm
    closeImpedance := min(0.9999, max(0.0001, solverImpedance[1]));
    deepImpedance := min(0.9999, max(0.0001, solverImpedance[2]));
    width := max(0, solverImpedance[3]);
    midpoint := min(0.9999, max(0.0001, solverImpedance[4]));
    power := max(1, solverImpedance[5]);
    if width <= 1e-15 then
      impedance := (closeImpedance + deepImpedance) / 2;
    else
      position := min(1, abs(gap) / width);
      blend := if position <= midpoint then midpoint * (position / midpoint)^power
        else 1 - (1 - midpoint) * ((1 - position) / (1 - midpoint))^power;
      impedance := closeImpedance + blend * (deepImpedance - closeImpedance);
    end if;
    if solverReference[1] > 0 and solverReference[2] > 0 then
      timeConstant := if referenceSafety then max(solverReference[1], 2 * step) else solverReference[1];
      stiffness := impedance / (deepImpedance * timeConstant * solverReference[2])^2;
      damping := 2 / (deepImpedance * timeConstant);
    else
      stiffness := -solverReference[1] * impedance / deepImpedance^2;
      damping := -solverReference[2] / deepImpedance;
    end if;
    reference := -damping * velocity - fill(stiffness * gap, size(velocity, 1));
    annotation(Documentation(info="<html>
<p>The impedance uses a piecewise power curve. All edges of a pyramid
share the signed normal gap. Relative edge velocities supply the distinct
damping terms. See the <a href='https://mujoco.readthedocs.io/en/3.11.0/modeling.html#reference'>MuJoCo reference acceleration formulas</a>.</p>
</html>"));
  end referenceAcceleration;

  function regularization
    "Rest-configuration diagonal approximation for a contact row"
    input Real bodyInverseWeight "Sum of the translational inverse weights of the two bodies";
    input Real tangentialFriction "First tangential coefficient in the contact frame";
    input Integer dimension;
    input Real frictionImpedanceRatio = 1;
    input Real impedance;
    output Real coefficient;
    output Real diagonalApproximation;
  protected
    Real frictionSquared;
  algorithm
    frictionSquared := tangentialFriction^2;
    diagonalApproximation := if dimension == 1 then bodyInverseWeight else
      bodyInverseWeight * 2 * frictionSquared * (1 + frictionSquared) / frictionImpedanceRatio;
    coefficient := max(1e-15, diagonalApproximation * (1 - impedance) / impedance);
  end regularization;

  function assemble
    "Assemble friction-loss and point-contact rows into one constrained step"
    input Integer rowCapacity;
    input Integer parent[:];
    input Integer firstDof[size(parent, 1)];
    input Integer dofCount[size(parent, 1)];
    input Integer joint[size(parent, 1)];
    input Real bodyPosition[size(parent, 1), 3];
    input Real bodyRotation[size(parent, 1), 3, 3];
    input Real bodyInverseWeight[size(parent, 1)];
    input Real jointAnchor[:, 3];
    input Real jointAxis[size(jointAnchor, 1), 3];
    input Real velocity[:];
    input Real dryFriction[size(velocity, 1)];
    input Real jointInverseWeight[size(velocity, 1)];
    input Real jointReference[size(velocity, 1), 2];
    input Real jointImpedance[size(velocity, 1), 5];
    input Integer contactCount;
    input Integer bodyPair[:, 2] "First and second body indices, ordered as in the contact frames";
    input Integer contactDimension[size(bodyPair, 1)];
    input Real point[size(bodyPair, 1), 3];
    input Real basis[size(bodyPair, 1), 3, 3];
    input Real friction[size(bodyPair, 1), 5];
    input Real gap[size(bodyPair, 1)];
    input Real contactReference[size(bodyPair, 1), 2];
    input Real contactImpedance[size(bodyPair, 1), 5];
    input Real frictionImpedanceRatio;
    input Real step(unit = "s");
    input Integer limitDof[:] = fill(1,0) "Velocity coordinate of each limited hinge or slide";
    input Real limitPosition[size(limitDof,1)] = zeros(size(limitDof,1));
    input Real limitRange[size(limitDof,1),2] = zeros(size(limitDof,1),2);
    input Real limitMargin[size(limitDof,1)] = zeros(size(limitDof,1));
    input Real limitReference[size(limitDof,1),2] = {{0.02,1} for i in 1:size(limitDof,1)};
    input Real limitImpedance[size(limitDof,1),5] = {{0.9,0.95,0.001,0.5,2} for i in 1:size(limitDof,1)};
    input Boolean enableJointLimits = true;
    output Real jacobian[rowCapacity, size(velocity, 1)];
    output Real reference[rowCapacity];
    output Real diagonal[rowCapacity] "Constraint regularization, including safe padding";
    output Real limit[rowCapacity] "Dry friction bounds, or zero for unilateral rows";
    output Real rowCount "Number of active rows as a continuous diagnostic";
  protected
    Integer dofs = size(velocity, 1);
    Integer first;
    Integer second;
    Integer used;
    Integer activeRows;
    Real impedance;
    Real coordinateReference[1];
    Real distance;
    Real direction;
    Integer dof;
    Real relativeLinear[3, size(velocity, 1)];
    Real relativeAngular[3, size(velocity, 1)];
    Real jacobianAtPoint[10, size(velocity, 1)];
    Real referenceAtPoint[10];
    Real regularizationAtPoint;
    Real unusedWeight;
  algorithm
    assert(contactCount >= 0 and contactCount <= size(bodyPair, 1), "Invalid number of active contacts");
    jacobian := zeros(rowCapacity, dofs);
    reference := zeros(rowCapacity);
    diagonal := ones(rowCapacity);
    limit := zeros(rowCapacity);
    activeRows := 0;
    for index in 1:dofs loop
      if dryFriction[index] > 0 then
        activeRows := activeRows + 1;
        assert(activeRows <= rowCapacity, "Dry friction rows exceed the constraint capacity");
        (coordinateReference, impedance) := referenceAcceleration(
          0, {velocity[index]}, jointReference[index, :], jointImpedance[index, :], step);
        jacobian[activeRows, index] := 1;
        reference[activeRows] := coordinateReference[1];
        diagonal[activeRows] := max(1e-15, jointInverseWeight[index] * (1 - impedance) / impedance);
        limit[activeRows] := dryFriction[index];
      end if;
    end for;
    // Scalar joint limits, after dry friction and before contact rows.
    // MuJoCo 3.11.0, engine_core_constraint.c, mj_instantiateLimit (Apache-2.0).
    // Copyright 2021 DeepMind Technologies Limited.
    for index in 1:(if enableJointLimits then size(limitDof,1) else 0) loop
      dof := limitDof[index];
      assert(dof >= 1 and dof <= dofs, "Joint limit coordinate out of bounds");
      assert(limitRange[index,1] <= limitRange[index,2] and limitMargin[index] >= 0,
        "Invalid joint limits or margin");
      for side in 1:2 loop
        direction := if side == 1 then 1 else -1;
        distance := direction * (limitPosition[index] - limitRange[index,side]);
        if distance < limitMargin[index] then
          activeRows := activeRows + 1;
          assert(activeRows <= rowCapacity, "Joint limit rows exceed the constraint capacity");
          (coordinateReference, impedance) := referenceAcceleration(distance-limitMargin[index],
            {direction*velocity[dof]}, limitReference[index,:], limitImpedance[index,:], step);
          jacobian[activeRows,dof] := direction;
          reference[activeRows] := coordinateReference[1];
          diagonal[activeRows] := max(1e-15, jointInverseWeight[dof]*(1-impedance)/impedance);
        end if;
      end for;
    end for;
    for index in 1:contactCount loop
      first := bodyPair[index, 1];
      second := bodyPair[index, 2];
      (relativeLinear, relativeAngular) := relativePointJacobians(first, second, dofs, parent, firstDof, dofCount,
        joint, bodyPosition, bodyRotation, jointAnchor, jointAxis, point[index, :]);
      (jacobianAtPoint, used) := rows(relativeLinear, relativeAngular,
        basis[index, :, :], friction[index, :], contactDimension[index]);
      assert(activeRows + used <= rowCapacity, "Point contacts exceed the constraint capacity");
      (referenceAtPoint, impedance) := referenceAcceleration(gap[index], jacobianAtPoint * velocity,
        contactReference[index, :], contactImpedance[index, :], step);
      (regularizationAtPoint, unusedWeight) := regularization(
        (if first == 0 then 0 else bodyInverseWeight[first]) + bodyInverseWeight[second],
        friction[index, 1], contactDimension[index], frictionImpedanceRatio, impedance);
      for row in 1:used loop
        jacobian[activeRows + row, :] := jacobianAtPoint[row, :];
        reference[activeRows + row] := referenceAtPoint[row];
        diagonal[activeRows + row] := regularizationAtPoint;
      end for;
      activeRows := activeRows + used;
    end for;
    rowCount := activeRows;
  end assemble;
  annotation(Documentation(info="<html>
<p>Start with the relative motion of the second body with respect to the first. In
<a href=\"modelica://Rumoca.Collision.PyramidalContact.rows\">rows</a> the contact basis
has the world normal in row one and two tangents below it. Contact dimensions 1, 3, 4
and 6 generate 1, 4, 6 and 10 active rows respectively. Pass the returned count on to
the solver so padding stays inactive.</p>
</html>"));
end PyramidalContact;
