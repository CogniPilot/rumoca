// SPDX-License-Identifier: Apache-2.0
// Derived from MuJoCo Warp 4.1.0, Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Benchmarks.MuJoCo.Warp;
package NewtonArithmetic "Shared dense primal arithmetic and Newton updates in MuJoCo Warp order"
  import Rumoca.MathUtilities.fusedMultiplyAdd;
  import Rumoca.Benchmarks.MuJoCo.ConstraintState;
  import Rumoca.Benchmarks.MuJoCo.Warp.BinnedSum;

  constant Integer massIndexRadix = 4294967296
    "Places the packed inertia address above the 32-bit vector coordinate";

  function usePreviousAcceleration "Select the source before accessing the per-DOF buffers"
    input Integer activeRows;
    input Boolean warmStart, smoothComputed;
    output Boolean previous;
  algorithm
    previous := not smoothComputed or (warmStart and activeRows > 0);
  end usePreviousAcceleration;

  function initialAccelerationElement "Choose the warm or smooth acceleration for a single DOF"
    input Real smooth, previous;
    input Integer activeRows;
    input Boolean warmStart, smoothComputed;
    output Real acceleration;
  algorithm
    acceleration := if usePreviousAcceleration(activeRows, warmStart, smoothComputed) then previous else smooth;
  end initialAccelerationElement;

  function initialAcceleration "Choose the initial acceleration for non-discrete dynamics"
    input Real smooth[:];
    input Real previous[size(smooth, 1)];
    input Integer activeRows;
    input Boolean warmStart;
    input Boolean smoothComputed;
    output Real acceleration[size(smooth, 1)];
  algorithm
    for axis in 1:size(smooth, 1) loop
      acceleration[axis] := initialAccelerationElement(smooth[axis], previous[axis], activeRows, warmStart, smoothComputed);
    end for;
  end initialAcceleration;

  function massProductRow "Accumulate one packed inertia row in gather order"
    input Real mass[:];
    input Integer rowOffset[:] "Zero-based starts of the gather lists, including the final end";
    input Integer gather[:] "Zero-based mass address and vector coordinate packed into one word";
    input Real x[size(rowOffset, 1) - 1];
    input Integer row;
    output Real value;
  protected
    Integer point, pastLast, entry, column, address;
  algorithm
    value := 0;
    point := rowOffset[row];
    pastLast := rowOffset[row + 1];
    while point < pastLast loop
      entry := gather[point + 1];
      column := mod(entry, massIndexRadix);
      address := div(entry, massIndexRadix);
      value := fusedMultiplyAdd(mass[address + 1], x[column + 1], value);
      point := point + 1;
    end while;
  end massProductRow;

  function massProduct "Gather the packed symmetric inertia product in row order"
    input Real mass[:];
    input Integer rowOffset[:] "Zero-based starts of the gather lists, including the final end";
    input Integer gather[:] "Zero-based mass address and vector coordinate packed into one word";
    input Real x[size(rowOffset, 1) - 1];
    output Real product[size(x, 1)];
  algorithm
    for row in 1:size(x, 1) loop
      product[row] := massProductRow(mass, rowOffset, gather, x, row);
    end for;
  end massProduct;

  function sparseJacobianResidual "Form one sparse Newton row in stored column order"
    input Real coefficient[:];
    input Integer column[size(coefficient, 1)] "Zero-based velocity coordinates";
    input Real x[:];
    input Integer entries;
    input Real reference;
    output Real residual;
  algorithm
    residual := 0;
    for j in 1:size(coefficient, 1) loop
      if j > entries then
        break;
      end if;
      residual := fusedMultiplyAdd(coefficient[j], x[column[j] + 1], residual);
    end for;
    residual := residual - reference;
  end sparseJacobianResidual;

  function jacobianProduct "Form dense row products using one ordered accumulation per row"
    input Real jacobian[:, :];
    input Real x[:] "Active coordinates before padding";
    input Integer activeRows;
    output Real product[size(jacobian, 1)];
  protected
    Real value;
  algorithm
    product := zeros(size(jacobian, 1));
    for row in 1:size(jacobian, 1) loop
      if row > activeRows then
        break;
      end if;
      value := 0;
      for axis in 1:size(x, 1) loop
        value := fusedMultiplyAdd(jacobian[row, axis], x[axis], value);
      end for;
      product[row] := value;
    end for;
  end jacobianProduct;

  function jacobianResidual "Subtract the reference from the active rows of the dense product"
    input Real jacobian[:, :];
    input Real x[:];
    input Real reference[size(jacobian, 1)];
    input Integer activeRows;
    output Real residual[size(jacobian, 1)];
  algorithm
    residual := jacobianProduct(jacobian, x, activeRows);
    for row in 1:size(jacobian, 1) loop
      if row > activeRows then
        break;
      end if;
      residual[row] := residual[row] - reference[row];
    end for;
  end jacobianResidual;

  function scalarConstraint "Evaluate one equality, dry friction, or unilateral row"
    input Real residual, inverseRegularization, frictionLoss;
    input Boolean equalityRow, frictionRow;
    output Real force;
    output Integer state;
  protected
    Real limit;
    Real negativeRegularization;
  algorithm
    // Warp scalar negation is subtraction from zero in the row-force kernel.
    negativeRegularization := 0 - inverseRegularization;
    if equalityRow then
      state := ConstraintState.Quadratic;
      force := negativeRegularization*residual;
    elseif frictionRow then
      limit := frictionLoss/(if inverseRegularization <> 0 then inverseRegularization else minimum);
      if residual <= -limit then
        state := ConstraintState.LinearNegative;
        force := frictionLoss;
      elseif residual >= limit then
        state := ConstraintState.LinearPositive;
        force := 0 - frictionLoss;
      else
        state := ConstraintState.Quadratic;
        force := negativeRegularization*residual;
      end if;
    elseif residual >= 0 then
      state := ConstraintState.Satisfied;
      force := 0;
    else
      state := ConstraintState.Quadratic;
      force := negativeRegularization*residual;
    end if;
  end scalarConstraint;

  function trackedConstraint "Evaluate a scalar row and report the two Newton state transitions"
    input Real residual, inverseRegularization, frictionLoss;
    input Boolean equalityRow, frictionRow;
    input Integer previousState;
    output Real force;
    output Integer state;
    output Boolean quadraticChanged, stateChanged;
  algorithm
    (force, state) := scalarConstraint(residual, inverseRegularization, frictionLoss,
      equalityRow, frictionRow);
    quadraticChanged := (previousState == ConstraintState.Quadratic) <> (state == ConstraintState.Quadratic);
    stateChanged := previousState <> state;
  end trackedConstraint;

  function scalarConstraints "Evaluate equality, dry friction, and unilateral row forces"
    input Real residual[:];
    input Real inverseRegularization[size(residual, 1)];
    input Real frictionLoss[size(residual, 1)];
    input Integer equalities;
    input Integer frictionRows;
    input Integer activeRows;
    output Real force[size(residual, 1)];
    output Integer state[size(residual, 1)];
  algorithm
    assert(equalities >= 0 and frictionRows >= 0 and equalities + frictionRows <= activeRows
      and activeRows <= size(residual, 1), "Invalid active constraint row prefix");
    force := zeros(size(residual, 1));
    state := fill(ConstraintState.Satisfied, size(residual, 1));
    for row in 1:size(residual, 1) loop
      if row > activeRows then
        break;
      end if;
      (force[row], state[row]) := scalarConstraint(residual[row], inverseRegularization[row], frictionLoss[row],
        row <= equalities, row <= equalities + frictionRows);
    end for;
  end scalarConstraints;

  function constraints "Evaluate scalar rows and any complete elliptic contacts"
    input Real residual[:], inverseRegularization[size(residual, 1)];
    input Integer activeRows, coneLayout[:];
    input Real coneFriction[size(coneLayout, 1), 5], muScale;
    input Integer equalities = 0, frictionRows = 0;
    input Real frictionLoss[size(residual, 1)] = zeros(size(residual, 1));
    output Real force[size(residual, 1)];
    output Integer state[size(residual, 1)];
    output Real coefficients[size(residual, 1), 6], coneWeight[size(residual, 1)];
  algorithm
    (force, state) := scalarConstraints(residual, inverseRegularization, frictionLoss, equalities,
      frictionRows, activeRows);
    if size(coneLayout, 1) > 0 then
      (force, state, coefficients, coneWeight) := EllipticCone.evaluateRows(residual, inverseRegularization, force, state,
        coneLayout, coneFriction, muScale);
    else
      coefficients := zeros(size(residual, 1), 6);
      coneWeight := zeros(size(residual, 1));
    end if;
  end constraints;

  function sparseConstraintForce "Gather the deterministic sparse JTDAJ block contributions for one DOF"
    input Real jacobian[:], force[:];
    input Integer column[size(jacobian, 1)];
    input Integer rowOffset[size(force, 1)], rowWidth[size(force, 1)];
    input Integer groupHead[size(force, 1)], groupRows[size(force, 1)];
    input Integer groups, frictionRow, axis;
    output Real generalizedForce;
  protected
    Real contribution[size(force, 1)], blockForce;
    Integer head, members, first, width, count;
    Boolean live;
  algorithm
    generalizedForce := if frictionRow >= 0 then force[frictionRow + 1] else 0;
    contribution := zeros(size(force, 1));
    count := 0;
    for group in 1:size(groupHead, 1) loop
      if group > groups then
        break;
      end if;
      head := groupHead[group] + 1;
      members := groupRows[group];
      first := rowOffset[head];
      width := rowWidth[head];
      for j in 1:size(jacobian, 1) loop
        if j > width then
          break;
        end if;
        if column[first + j] == axis then
          blockForce := 0;
          live := false;
          for k in 1:size(force, 1) loop
            if k > members then
              break;
            end if;
            live := live or force[head + k - 1] <> 0;
            blockForce := fusedMultiplyAdd(jacobian[first + j + (k - 1)*width], force[head + k - 1], blockForce);
          end for;
          if live then
            count := count + 1;
            contribution[count] := blockForce;
          end if;
          break;
        end if;
      end for;
    end for;
    if count > 0 then
      generalizedForce := generalizedForce + BinnedSum.sum(contribution, count);
    end if;
  end sparseConstraintForce;

  function deterministicGradientNorm "Round the sum of squared gradient entries as Warp's deterministic atomics"
    input Real gradient[:];
    output Real norm;
  protected
    Real squares[size(gradient, 1)];
  algorithm
    squares := gradient .* gradient;
    norm := BinnedSum.sum(squares);
  end deterministicGradientNorm;

  function gradientElement "Subtract the smooth and constraint forces in Warp order"
    input Real massAcceleration, smoothForce, generalizedForce;
    output Real value;
  algorithm
    value := (massAcceleration - smoothForce) - generalizedForce;
  end gradientElement;

  function gradient "Accumulate generalized constraint forces and form the gradient"
    input Real jacobian[:, :];
    input Real force[size(jacobian, 1)];
    input Real massAcceleration[:];
    input Real smoothForce[size(massAcceleration, 1)];
    input Integer activeRows;
    output Real generalizedForce[size(massAcceleration, 1)];
    output Real value[size(massAcceleration, 1)];
  protected
    Real accum;
  algorithm
    for axis in 1:size(massAcceleration, 1) loop
      accum := 0;
      for row in 1:size(jacobian, 1) loop
        if row > activeRows then
          break;
        end if;
        accum := fusedMultiplyAdd(jacobian[row, axis], force[row], accum);
      end for;
      generalizedForce[axis] := accum;
      value[axis] := gradientElement(massAcceleration[axis], smoothForce[axis], accum);
    end for;
  end gradient;

  function addInertiaDiagonal "Add one diagonal entry in physical DOF order"
    input Real trace, diagonal;
    output Real result;
  algorithm
    result := trace + diagonal;
  end addInertiaDiagonal;

  function inverseInertiaTrace "Clamp the trace before taking its reciprocal"
    input Real trace;
    output Real scale;
  algorithm
    // Warp's Float32 max keeps the positive floor when the trace is NaN.
    scale := 1/(if trace > minimum then trace else minimum);
  end inverseInertiaTrace;

  function inertiaScale "Reciprocal of the ascending sum of the mass diagonal"
    input Real mass[:];
    input Integer diagonal[:] "Packed entry for each diagonal, in DOF order";
    output Real scale;
  protected
    Real trace;
  algorithm
    trace := 0;
    for axis in 1:size(diagonal, 1) loop
      trace := addInertiaDiagonal(trace, mass[diagonal[axis]]);
    end for;
    scale := inverseInertiaTrace(trace);
  end inertiaScale;

  function hessian "Assemble the padded Hessian using the dense Warp tile contraction"
    input Real mass[:];
    input Integer massRow[size(mass, 1)] "One-based row of each lower-triangle entry";
    input Integer massColumn[size(mass, 1)] "One-based column of each lower-triangle entry";
    input Real jacobian[:, :] "Constraint storage including padding";
    input Real inverseRegularization[size(jacobian, 1)];
    input Integer state[size(jacobian, 1)];
    input Integer activeAxes;
    input Integer activeRows;
    input Integer rowTileWidth "Warp constraint rows per reduction tile";
    output Real H[size(jacobian, 2), size(jacobian, 2)];
  protected
    Real weights[size(jacobian, 1)];
  algorithm
    weights := {if row <= activeRows and state[row] == ConstraintState.Quadratic then inverseRegularization[row] else 0
      for row in 1:size(jacobian, 1)};
    H := weightedHessian(mass, massRow, massColumn, jacobian, weights, activeAxes, activeRows, rowTileWidth);
  end hessian;

  function weightedHessian "Contract the effective Jacobian against one weight per row"
    input Real mass[:];
    input Integer massRow[size(mass, 1)], massColumn[size(mass, 1)];
    input Real jacobian[:, :];
    input Real weights[size(jacobian, 1)];
    input Integer activeAxes, activeRows, rowTileWidth;
    output Real H[size(jacobian, 2), size(jacobian, 2)];
  protected
    Integer axes = size(jacobian, 2);
    Integer rows = size(jacobian, 1);
    Integer first;
    Integer constraint;
    Real weighted[rows, axes];
    Real accum;
  algorithm
    H := zeros(axes, axes);
    for axis in 1:axes loop
      if axis > activeAxes then
        H[axis, axis] := 1;
      end if;
    end for;
    for entry in 1:size(mass, 1) loop
      H[massColumn[entry], massRow[entry]] := mass[entry];
    end for;
    for row in 1:rows loop
      for axis in 1:axes loop
        weighted[row, axis] := jacobian[row, axis]*weights[row];
      end for;
    end for;
    for tile in 1:div(rows + rowTileWidth - 1, rowTileWidth) loop
      first := (tile - 1)*rowTileWidth + 1;
      if first > activeRows then
        break;
      end if;
      for row in 1:axes loop
        for column in 1:axes loop
          accum := 0;
          for lane in 1:rowTileWidth loop
            constraint := first + lane - 1;
            if constraint <= rows then
              accum := fusedMultiplyAdd(weighted[constraint, row], jacobian[constraint, column], accum);
            end if;
          end for;
          H[row, column] := H[row, column] + accum;
        end for;
      end for;
    end for;
  end weightedHessian;

  function advance "Apply an accepted line-search step with separate product and sum rounding"
    input Real acceleration[:];
    input Real massAcceleration[size(acceleration, 1)];
    input Real residual[:];
    input Real search[size(acceleration, 1)];
    input Real massSearch[size(acceleration, 1)];
    input Real jacobianSearch[size(residual, 1)];
    input Integer activeRows;
    input Real alpha;
    output Real nextAcceleration[size(acceleration, 1)];
    output Real nextMassAcceleration[size(acceleration, 1)];
    output Real nextResidual[size(residual, 1)];
  algorithm
    nextAcceleration := acceleration + alpha*search;
    nextMassAcceleration := massAcceleration + alpha*massSearch;
    nextResidual := residual;
    for row in 1:size(residual, 1) loop
      if row > activeRows then
        break;
      end if;
      nextResidual[row] := residual[row] + alpha*jacobianSearch[row];
    end for;
  end advance;

  function hessianDelta "Accumulate one changed quadratic row in the upper triangle"
    input Real previous, left, right, inverseRegularization;
    input Integer state "Constraint state after the step";
    output Real delta;
  protected
    Real weight;
  algorithm
    delta := previous;
    if left <> 0 and right <> 0 then
      weight := inverseRegularization*left;
      delta := if state == ConstraintState.Quadratic then
        previous + weight*right else previous - weight*right;
    end if;
  end hessianDelta;

  function updateHessian "Adjust the upper Hessian for changes in quadratic row membership"
    input Real H[:, :];
    input Real jacobian[:, size(H, 2)];
    input Real inverseRegularization[size(jacobian, 1)];
    input Integer state[size(jacobian, 1)] "Constraint state after the step";
    input Integer changes[:] "One-based row indices in change-recording order";
    input Integer changedRows "Number of valid indices in changes";
    input Integer activeAxes;
    output Real updated[size(H, 1), size(H, 2)];
  protected
    Integer constraint;
    Real delta;
  algorithm
    updated := H;
    if changedRows > 0 then
      for column in 1:activeAxes loop
        for row in 1:column loop
          delta := 0;
          for change in 1:changedRows loop
            constraint := changes[change];
            delta := hessianDelta(delta, jacobian[constraint, row], jacobian[constraint, column],
              inverseRegularization[constraint], state[constraint]);
          end for;
          if delta <> 0 then
            updated[row, column] := H[row, column] + delta;
          end if;
        end for;
      end for;
    end if;
  end updateHessian;

  function rescaleGradient "Reuse the Newton direction while the constraint states are unchanged"
    input Real scale "Scale of the last rebuilt gradient";
    input Real gradientSquared;
    input Real decrement;
    input Real alpha "Accepted step on the same search direction";
    output Real nextScale;
    output Real nextGradientSquared;
    output Real nextDecrement;
  protected
    Real ratio;
    Real ratioSquared;
  algorithm
    nextScale := scale - alpha;
    ratio := if scale <> 0 then nextScale/scale else 0;
    ratioSquared := ratio*ratio;
    nextGradientSquared := gradientSquared*ratioSquared;
    nextDecrement := decrement*ratioSquared;
  end rescaleGradient;

  function recoverForceElement "Recover one force component from the scaled gradient"
    input Real massAcceleration, smoothForce, gradientValue, gradientScale;
    output Real force;
  algorithm
    force := fusedMultiplyAdd(gradientScale, -gradientValue, massAcceleration - smoothForce);
  end recoverForceElement;

  function recoverForce "Recover generalized constraint force from the scaled gradient"
    input Real massAcceleration[:];
    input Real smoothForce[size(massAcceleration, 1)];
    input Real gradientValue[size(massAcceleration, 1)];
    input Real gradientScale;
    input Integer activeRows;
    output Real force[size(massAcceleration, 1)];
  algorithm
    for axis in 1:size(massAcceleration, 1) loop
      force[axis] := if activeRows > 0 then recoverForceElement(
        massAcceleration[axis], smoothForce[axis], gradientValue[axis], gradientScale) else 0;
    end for;
  end recoverForce;

  function convergenceMetrics "Scaled criteria available before loading the Newton decrement"
    input Real inertia, improvement, gradientSquared;
    output Real values[3];
  algorithm
    values := {inertia*improvement, inertia*sqrt(gradientSquared), inertia*0.5};
  end convergenceMetrics;

  function convergedFromMetrics "Test the scaled criteria in the sparse solver's evaluation order"
    input Real values[3];
    input Real alpha, tolerance, decrement;
    output Boolean done;
  protected
    Real modelImprovement;
  algorithm
    modelImprovement := values[3]*decrement;
    done := (values[1] < tolerance and values[1] > 0)
      or values[2] < tolerance or alpha == 0 or modelImprovement < tolerance;
  end convergedFromMetrics;

  function converged "Check Warp's Newton stopping criteria after a line-search step"
    input Real inertia;
    input Real gradientSquared;
    input Real decrement;
    input Real improvement;
    input Real alpha;
    input Real tolerance;
    output Boolean done;
  algorithm
    done := convergedFromMetrics(convergenceMetrics(inertia, improvement, gradientSquared),
      alpha, tolerance, decrement);
  end converged;

protected
  constant Real minimum = 1e-15 "Smallest denominator used by MuJoCo Warp";

  annotation(Documentation(info = "<html>
<p>These functions express the dense-Jacobian CUDA solver's initialization
and accepted-step arithmetic for scalar rows. Use binary32 and preserve the specified fused
accumulations. The one-term-per-axis Jacobian accumulation applies to a
route that assigns the complete row to one thread. The packed gather lists
include the diagonal, preserve the producer's term order, and have unique
columns in each row.</p>
<p>In the Hessian, each constraint tile accumulates its weighted product
from zero before the rounded sum is added to the existing matrix. The
constraint capacity determines the tile width and the input carries the
padded rows for that layout.</p>
<p>The incremental Hessian update takes the row order recorded by the
constraint-update operation. If the constraint states are unchanged, the
gradient and direction can be kept at their last rebuilt values. The
gradient scale tracks the remaining distance along that direction.</p>
</html>"));
end NewtonArithmetic;
