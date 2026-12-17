// SPDX-License-Identifier: Apache-2.0
// Derived from MuJoCo Warp 4.1.0, Copyright 2025 The Newton Developers.
within Rumoca.Benchmarks.MuJoCo.Warp;
package NewtonArithmetic "Shared dense primal arithmetic and Newton updates in MuJoCo Warp order"
  import Rumoca.MathUtilities.fusedMultiplyAdd;
  import Rumoca.Benchmarks.MuJoCo.ConstraintState;

  constant Integer massIndexRadix = 4294967296
    "Places the packed inertia address above the 32-bit vector coordinate";

  function initialAcceleration "Choose the initial acceleration for non-discrete dynamics"
    input Real smooth[:];
    input Real previous[size(smooth, 1)];
    input Integer activeRows;
    input Boolean warmStart;
    input Boolean smoothComputed;
    output Real acceleration[size(smooth, 1)];
  algorithm
    acceleration := if not smoothComputed or (warmStart and activeRows > 0) then previous else smooth;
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

  function scalarConstraints "Evaluate equality, dry friction, and unilateral row forces"
    input Real residual[:];
    input Real inverseRegularization[size(residual, 1)];
    input Real frictionLoss[size(residual, 1)];
    input Integer equalities;
    input Integer frictionRows;
    input Integer activeRows;
    output Real force[size(residual, 1)];
    output Integer state[size(residual, 1)];
  protected
    Real limit;
    Real D;
  algorithm
    assert(equalities >= 0 and frictionRows >= 0 and equalities + frictionRows <= activeRows
      and activeRows <= size(residual, 1), "Invalid active constraint row prefix");
    force := zeros(size(residual, 1));
    state := fill(ConstraintState.Satisfied, size(residual, 1));
    for row in 1:size(residual, 1) loop
      if row > activeRows then
        break;
      end if;
      D := inverseRegularization[row];
      if row > equalities and row <= equalities + frictionRows then
        limit := frictionLoss[row]/(if D <> 0 then D else minimum);
        if residual[row] <= -limit then
          state[row] := ConstraintState.LinearNegative;
          force[row] := frictionLoss[row];
        elseif residual[row] >= limit then
          state[row] := ConstraintState.LinearPositive;
          force[row] := -frictionLoss[row];
        else
          state[row] := ConstraintState.Quadratic;
          force[row] := (-D)*residual[row];
        end if;
      elseif row <= equalities or not (residual[row] >= 0) then
        state[row] := ConstraintState.Quadratic;
        force[row] := (-D)*residual[row];
      end if;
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
      value[axis] := (massAcceleration[axis] - smoothForce[axis]) - accum;
    end for;
  end gradient;

  function inertiaScale "Reciprocal of the ascending sum of the mass diagonal"
    input Real mass[:];
    input Integer diagonal[:] "Packed entry for each diagonal, in DOF order";
    output Real scale;
  protected
    Real trace;
  algorithm
    trace := 0;
    for axis in 1:size(diagonal, 1) loop
      trace := trace + mass[diagonal[axis]];
    end for;
    scale := 1/max(minimum, trace);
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
    Real left;
    Real right;
    Real weight;
  algorithm
    updated := H;
    if changedRows > 0 then
      for column in 1:activeAxes loop
        for row in 1:column loop
          delta := 0;
          for change in 1:changedRows loop
            constraint := changes[change];
            left := jacobian[constraint, row];
            right := jacobian[constraint, column];
            if left <> 0 and right <> 0 then
              weight := inverseRegularization[constraint]*left;
              if state[constraint] == ConstraintState.Quadratic then
                delta := delta + weight*right;
              else
                delta := delta - weight*right;
              end if;
            end if;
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

  function recoverForce "Recover generalized constraint force from the scaled gradient"
    input Real massAcceleration[:];
    input Real smoothForce[size(massAcceleration, 1)];
    input Real gradientValue[size(massAcceleration, 1)];
    input Real gradientScale;
    input Integer activeRows;
    output Real force[size(massAcceleration, 1)];
  algorithm
    for axis in 1:size(massAcceleration, 1) loop
      force[axis] := if activeRows > 0 then fusedMultiplyAdd(
        -gradientScale, gradientValue[axis], massAcceleration[axis] - smoothForce[axis]) else 0;
    end for;
  end recoverForce;

  function converged "Check Warp's Newton stopping criteria after a line-search step"
    input Real inertia;
    input Real gradientSquared;
    input Real decrement;
    input Real improvement;
    input Real alpha;
    input Real tolerance;
    output Boolean done;
  protected
    Real scaledImprovement;
    Real gradientNorm;
    Real modelImprovement;
  algorithm
    scaledImprovement := inertia*improvement;
    gradientNorm := inertia*sqrt(gradientSquared);
    modelImprovement := (inertia*0.5)*decrement;
    done := alpha == 0 or (scaledImprovement > 0 and scaledImprovement < tolerance)
      or gradientNorm < tolerance or modelImprovement < tolerance;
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
