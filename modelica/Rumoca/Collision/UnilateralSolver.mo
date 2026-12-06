// SPDX-License-Identifier: Apache-2.0
within Rumoca.Collision;
package UnilateralSolver "Newton solve for coupled contact and dry friction rows"
  function solve "Solve generalized acceleration with regularized constraint forces"
    input Real mass[:, size(mass, 1)] "Symmetric positive-definite generalized mass";
    input Real jacobian[:, size(mass, 1)] "Normal or friction pyramid row Jacobians";
    input Real regularization[size(jacobian, 1)] "Positive diagonal constraint regularization";
    input Real reference[size(jacobian, 1)] "Reference constraint accelerations";
    input Real free[size(mass, 1)] "Acceleration in the absence of constraints";
    input Real tolerance = 1e-10 "Maximum absolute gradient at the returned acceleration";
    input Integer maxIterations = 24 "Maximum Newton steps";
    input Real frictionLimit[size(reference, 1)] = zeros(size(reference, 1))
      "Maximum dry friction magnitude, or zero for a unilateral row";
    input Real warmAcceleration[size(free, 1)] = free
      "Previous constrained acceleration, checked against the unconstrained start";
    output Real acceleration[size(free, 1)];
    output Real force[size(reference, 1)] "Unilateral or bounded dry friction multipliers";
    output Boolean converged;
  protected
    Real residual[size(reference, 1)];
    Real gradient[size(free, 1)];
    Real transition[size(reference, 1)];
    Real warmCorrection[size(free, 1)];
    Real warmResidual[size(reference, 1)];
    Real massCorrection[size(free, 1)];
  algorithm
    assert(maxIterations > 0 and tolerance > 0, "The Newton iteration controls must be positive");
    for i in 1:size(reference, 1) loop
      assert(regularization[i] > 0, "Constraint regularization must be positive");
      assert(frictionLimit[i] >= 0, "Dry friction limits must be nonnegative");
    end for;
    transition := regularization .* frictionLimit;
    acceleration := free;
    residual := jacobian * acceleration - reference;
    warmCorrection := warmAcceleration - free;
    if max(abs(warmCorrection)) > 0 then
      warmResidual := jacobian * warmAcceleration - reference;
      if 0.5 * (warmCorrection * (mass * warmCorrection)) +
        penaltyDifference(warmResidual, residual, regularization, transition) < 0 then
        acceleration := warmAcceleration;
        residual := warmResidual;
      end if;
    end if;
    massCorrection := mass * (acceleration - free);
    (force, gradient) := evaluate(jacobian, regularization, transition, massCorrection, residual);
    for iteration in 1:maxIterations loop
      if not (max(abs(gradient)) > tolerance) then
        break;
      end if;
      (acceleration, residual, massCorrection) := newtonStep(
        mass, jacobian, regularization, transition, acceleration, gradient, residual, massCorrection);
      (force, gradient) := evaluate(jacobian, regularization, transition, massCorrection, residual);
    end for;
    // Check the returned state directly so rounding in the incremental
    // products cannot hide a failure to reach the requested tolerance.
    residual := jacobian * acceleration - reference;
    massCorrection := mass * (acceleration - free);
    (force, gradient) := evaluate(jacobian, regularization, transition, massCorrection, residual);
    converged := max(abs(gradient)) <= tolerance;
    annotation(Documentation(info="<html>
<p>Minimizes the generalized inertia-weighted departure from free acceleration
plus the quadratic penalties of unilateral rows and the Huber penalties of
dry friction rows, scaled by their regularizations. Newton's matrix includes
exactly the active quadratic terms.
The line search follows the piecewise quadratic objective across active-set
changes. See the primal formulation in the
<a href='https://mujoco.readthedocs.io/en/3.11.0/computation/index.html#constraint-solver'>MuJoCo computation reference</a>.</p>
<p>Unilateral rows with nonnegative multipliers can represent joint limits,
frictionless normals or the rays of a pyramidal friction cone. A positive
friction limit bounds the multiplier of a dry friction row in both directions.
The caller supplies the assembled rows and maps the resulting multipliers to
physical contact wrenches. Equality rows and elliptic cones require different
cost terms.</p>
</html>"));
  end solve;

protected
  function projectedResidual
    input Real residual;
    input Real transition "Positive for a dry friction row";
    output Real projected;
  algorithm
    projected := if transition > 0 then max(-transition, min(transition, residual)) else min(0, residual);
  end projectedResidual;

  function penaltyDifference
    input Real candidate[:];
    input Real current[size(candidate, 1)];
    input Real regularization[size(candidate, 1)];
    input Real transition[size(candidate, 1)];
    output Real difference;
  protected
    Real candidateProjection;
    Real currentProjection;
  algorithm
    difference := 0;
    for i in 1:size(candidate, 1) loop
      candidateProjection := projectedResidual(candidate[i], transition[i]);
      currentProjection := projectedResidual(current[i], transition[i]);
      difference := difference + 0.5 * (
        candidateProjection * (2 * candidate[i] - candidateProjection) -
        currentProjection * (2 * current[i] - currentProjection)) / regularization[i];
    end for;
  end penaltyDifference;

  function evaluate
    input Real jacobian[:, :];
    input Real regularization[size(jacobian, 1)];
    input Real transition[size(jacobian, 1)];
    input Real massCorrection[size(jacobian, 2)];
    input Real residual[size(jacobian, 1)];
    output Real force[size(residual, 1)];
    output Real gradient[size(massCorrection, 1)];
  protected
    Real generalizedForce;
  algorithm
    for i in 1:size(residual, 1) loop
      force[i] := if transition[i] > 0 then -projectedResidual(residual[i], transition[i]) / regularization[i]
        else max(0, -residual[i] / regularization[i]);
    end for;
    for column in 1:size(jacobian, 2) loop
      generalizedForce := 0;
      for row in 1:size(jacobian, 1) loop
        generalizedForce := generalizedForce + jacobian[row, column] * force[row];
      end for;
      gradient[column] := massCorrection[column] - generalizedForce;
    end for;
  end evaluate;

  function newtonStep
    input Real mass[:, size(mass, 1)];
    input Real jacobian[:, size(mass, 1)];
    input Real regularization[size(jacobian, 1)];
    input Real transition[size(jacobian, 1)];
    input Real acceleration[size(mass, 1)];
    input Real gradient[size(mass, 1)];
    input Real residual[size(jacobian, 1)];
    input Real massCorrection[size(mass, 1)];
    output Real candidate[size(acceleration, 1)];
    output Real nextResidual[size(residual, 1)];
    output Real nextMassCorrection[size(mass, 1)];
  protected
    Real hessian[size(mass, 1), size(mass, 2)];
    Real direction[size(mass, 1)];
    Real rowDirection[size(jacobian, 1)];
    Real massDirection[size(mass, 1)];
    Real linearTerm;
    Real curvature;
    Real alpha;
    Real updateEntry;
    Integer columns[size(mass, 1)];
    Integer count;
    Integer left;
    Integer right;
  algorithm
    hessian := mass;
    columns := fill(0, size(mass, 1));
    for row in 1:size(residual, 1) loop
      if (if transition[row] > 0 then abs(residual[row]) < transition[row] else residual[row] < 0) then
        // A dry friction row touches one coordinate, while a contact row only
        // touches its two ancestor chains. Accumulate the same rank-one term
        // using their nonzero columns. The Cholesky solve reads only the
        // lower triangle, so upper entries need no contact updates.
        count := 0;
        for column in 1:size(mass, 1) loop
          if jacobian[row, column] <> 0 then
            count := count + 1;
            columns[count] := column;
          end if;
        end for;
        for i in 1:count loop
          left := columns[i];
          for j in 1:i loop
            right := columns[j];
            updateEntry := jacobian[row, left] * jacobian[row, right] / regularization[row];
            hessian[left, right] := hessian[left, right] + updateEntry;
          end for;
        end for;
      end if;
    end for;
    direction := solvePositiveDefinite(hessian, -gradient);
    rowDirection := jacobian * direction;
    massDirection := mass * direction;
    linearTerm := gradient * direction;
    curvature := direction * massDirection;
    alpha := lineMinimum(linearTerm, curvature, residual, rowDirection, regularization, transition);
    candidate := acceleration + alpha * direction;
    nextResidual := residual + alpha * rowDirection;
    nextMassCorrection := massCorrection + alpha * massDirection;
  end newtonStep;

  function solvePositiveDefinite "Solve from the lower triangle of the Newton matrix"
    input Real matrix[:, size(matrix, 1)];
    input Real rhs[size(matrix, 1)];
    output Real solution[size(rhs, 1)];
  protected
    Real lower[size(rhs, 1), size(rhs, 1)];
    Real forward[size(rhs, 1)];
    Real value;
    Real scale;
    Real workingEpsilon;
    Real one;
    Real floor;
  algorithm
    lower := zeros(size(rhs, 1), size(rhs, 1));
    forward := zeros(size(rhs, 1));
    solution := zeros(size(rhs, 1));
    scale := 1.0e-30;
    for i in 1:size(rhs, 1) loop
      scale := max(scale, abs(matrix[i,i]));
    end for;
    one := scale / scale;
    workingEpsilon := 1;
    for bit in 1:60 loop
      if one + 0.5 * workingEpsilon > one then
        workingEpsilon := 0.5 * workingEpsilon;
      end if;
    end for;
    floor := size(rhs, 1) * workingEpsilon * scale;
    // With one right-hand side, substitute as each Cholesky row finishes.
    // This avoids packing and transposing the factor for triangular solves.
    for i in 1:size(rhs, 1) loop
      for j in 1:i loop
        value := matrix[i,j];
        for k in 1:j-1 loop
          value := value - lower[i,k] * lower[j,k];
        end for;
        if i == j then
          assert(value > floor, "Unilateral constraint Newton system requires positive-definite mass");
          lower[i,i] := sqrt(value);
        else
          lower[i,j] := value / lower[j,j];
        end if;
      end for;
      value := rhs[i];
      for k in 1:i-1 loop
        value := value - lower[i,k] * forward[k];
      end for;
      forward[i] := value / lower[i,i];
    end for;
    for i in size(rhs, 1):-1:1 loop
      value := forward[i];
      for k in i+1:size(rhs, 1) loop
        value := value - lower[k,i] * solution[k];
      end for;
      solution[i] := value / lower[i,i];
    end for;
  end solvePositiveDefinite;

  function lineMinimum "Minimize the convex piecewise quadratic cost along a Newton direction"
    input Real linearTerm;
    input Real curvature;
    input Real residual[:];
    input Real direction[size(residual, 1)];
    input Real regularization[size(residual, 1)];
    input Real transition[size(residual, 1)];
    output Real alpha;
  protected
    Real lower;
    Real upper;
    Real slope;
    Real localCurvature;
    Real proposal;
  algorithm
    alpha := 1;
    (slope, localCurvature) := lineDerivatives(linearTerm, curvature, residual, direction,
      regularization, transition, alpha);
    if not (slope > 0) then
      return;
    end if;
    lower := 0;
    upper := 1;
    // The derivative is affine between constraint state changes. Newton
    // finds the minimum in one step within the final quadratic region.
    for iteration in 1:56 loop
      proposal := alpha - slope / localCurvature;
      alpha := if iteration <= 16 and proposal > lower and proposal < upper then proposal
        else (lower + upper) / 2;
      (slope, localCurvature) := lineDerivatives(linearTerm, curvature, residual, direction,
        regularization, transition, alpha);
      if abs(slope) <= 1e-13 * abs(linearTerm) then
        return;
      elseif slope > 0 then
        upper := alpha;
      else
        lower := alpha;
      end if;
    end for;
  end lineMinimum;

  function lineDerivatives
    input Real linearTerm;
    input Real curvature;
    input Real residual[:];
    input Real direction[size(residual, 1)];
    input Real regularization[size(residual, 1)];
    input Real transition[size(residual, 1)];
    input Real alpha;
    output Real slope;
    output Real localCurvature;
  protected
    Real atPoint;
  algorithm
    slope := linearTerm + alpha * curvature;
    localCurvature := curvature;
    for i in 1:size(residual, 1) loop
      atPoint := residual[i] + alpha * direction[i];
      slope := slope + direction[i] * (
        projectedResidual(atPoint, transition[i])
        - projectedResidual(residual[i], transition[i])) / regularization[i];
      if (if transition[i] > 0 then abs(atPoint) < transition[i] else atPoint < 0) then
        localCurvature := localCurvature + direction[i]^2 / regularization[i];
      end if;
    end for;
  end lineDerivatives;
end UnilateralSolver;
