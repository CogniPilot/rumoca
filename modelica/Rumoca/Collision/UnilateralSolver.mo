// SPDX-License-Identifier: Apache-2.0
// The scaled Newton termination follows MuJoCo 3.11.0's engine_solver.c.
// Copyright 2021 DeepMind Technologies Limited
// https://github.com/google-deepmind/mujoco/blob/b85fdca54f0e0038b804af146a0b4e94199e00d0/src/engine/engine_solver.c
// Initial acceleration selection follows the full-system primal comparison in engine_forward.c.
// https://github.com/google-deepmind/mujoco/blob/b85fdca54f0e0038b804af146a0b4e94199e00d0/src/engine/engine_forward.c#L880-L945
within Rumoca.Collision;
package UnilateralSolver "Newton solve for coupled contact and dry friction rows"
  partial function Solve "Solve the regularized unilateral and bounded friction problem"
    input Integer dofs;
    input Integer rows;
    input Real mass[dofs,dofs] "Symmetric positive-definite generalized mass";
    input Real jacobian[rows,dofs] "Normal or friction pyramid row Jacobians";
    input Real regularization[rows] "Positive diagonal constraint regularization";
    input Real reference[rows] "Reference constraint accelerations";
    input Real free[dofs] "Acceleration in the absence of constraints";
    input Real tolerance = 1e-10 "Maximum absolute gradient at the returned acceleration";
    input Integer maxIterations = 24 "Maximum Newton steps";
    input Real frictionLimit[rows] = zeros(rows)
      "Maximum dry friction magnitude, or zero for a unilateral row";
    input Real warmAcceleration[dofs] = free
      "Previous constrained acceleration, checked against the unconstrained start";
    input Real lineSearchTolerance = 1e-26 "Solver tolerance times the line search tolerance";
    input Real scaledTolerance = 0 "Positive to use inertia-scaled primal Newton termination";
    output Real acceleration[dofs];
    output Real force[rows] "Unilateral or bounded dry friction multipliers";
    output Boolean converged;
  end Solve;

  function newton "Coupled primal Newton method for a sized constraint problem"
    extends Solve;
  algorithm
    (acceleration,force,converged) := solve(
      mass,jacobian,regularization,reference,free,tolerance,maxIterations,
      frictionLimit,warmAcceleration,lineSearchTolerance,scaledTolerance);
  end newton;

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
    input Real lineSearchTolerance = 1e-26 "Solver tolerance times the line search tolerance";
    input Real scaledTolerance = 0 "Positive to use inertia-scaled primal Newton termination";
    output Real acceleration[size(free, 1)];
    output Real force[size(reference, 1)] "Unilateral or bounded dry friction multipliers";
    output Boolean converged;
  protected
    Integer steps;
  algorithm
    (acceleration, force, converged, steps) := solveWithStatistics(
      mass, jacobian, regularization, reference, free, tolerance, maxIterations,
      frictionLimit, warmAcceleration, lineSearchTolerance, scaledTolerance);
  end solve;

  function solveAccelerationPrefix "Solve the active prefix of padded constraints"
    input Real mass[:,size(mass,1)] "Symmetric positive-definite generalized mass";
    input Real jacobian[:,size(mass,1)];
    input Real regularization[size(jacobian,1)];
    input Real reference[size(jacobian,1)];
    input Real free[size(mass,1)];
    input Integer activeRows "Rows after this prefix have zero Jacobian, target and force limit";
    input Integer compactCapacity(min=1)=32;
    input Real frictionLimit[size(jacobian,1)]=zeros(size(jacobian,1));
    input Real scaledTolerance=0;
    output Real acceleration[size(mass,1)];
    output Boolean converged;
  protected
    Integer compact=min(compactCapacity,size(jacobian,1));
  algorithm
    assert(activeRows >= 0 and activeRows <= size(jacobian,1),
      "Active constraints exceed the row capacity");
    if activeRows == 0 then
      acceleration := free;
      converged := true;
    elseif activeRows <= compact and compact < size(jacobian,1) then
      (acceleration,,converged,) := Rumoca.Collision.UnilateralSolver.solveWithStatistics(
        mass,jacobian[1:compact,:],regularization[1:compact],
        reference[1:compact],free,frictionLimit=frictionLimit[1:compact],
        scaledTolerance=scaledTolerance,activeRows=activeRows);
    else
      (acceleration,,converged,) := Rumoca.Collision.UnilateralSolver.solveWithStatistics(
        mass,jacobian,regularization,reference,free,
        frictionLimit=frictionLimit,scaledTolerance=scaledTolerance,activeRows=activeRows);
    end if;
  end solveAccelerationPrefix;

  function solveWithStatistics "Solve and report the accepted Newton steps"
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
    input Real lineSearchTolerance = 1e-26 "Solver tolerance times the line search tolerance";
    input Real scaledTolerance = 0 "Positive to use inertia-scaled primal Newton termination";
    input Integer activeRows = size(reference, 1) "Number of rows before inactive padding";
    output Real acceleration[size(free, 1)];
    output Real force[size(reference, 1)] "Unilateral or bounded dry friction multipliers";
    output Boolean converged;
    output Integer steps "Accepted Newton steps";
  protected
    Boolean warmSelected;
  algorithm
    assert(maxIterations > 0 and tolerance > 0 and lineSearchTolerance >= 0,
      "The Newton iteration count and tolerance must be positive and the line search tolerance nonnegative");
    assert(scaledTolerance >= 0, "The scaled Newton tolerance must be nonnegative");
    assert(activeRows >= 0 and activeRows <= size(reference, 1),
      "Active constraints exceed the row capacity");
    warmSelected := useWarmAcceleration(mass, jacobian, regularization, reference,
      free, frictionLimit, warmAcceleration, activeRows);
    (acceleration, force, converged, steps) := solveFromAcceleration(
      mass, jacobian, regularization, reference, free, tolerance, maxIterations,
      frictionLimit, if warmSelected then warmAcceleration else free,
      lineSearchTolerance, scaledTolerance, activeRows);
    annotation(Documentation(info="<html>
<p>Keep each row's regularization, reference acceleration and friction limit in the same
order as the Jacobian. The default budget is 24 Newton steps. The returned
<code>steps</code> counts accepted steps and excludes trial evaluations inside the
line search.</p>
</html>"));
  end solveWithStatistics;

protected
  function solveFromAcceleration "Run Newton from a selected acceleration"
    input Real mass[:, size(mass, 1)];
    input Real jacobian[:, size(mass, 1)];
    input Real regularization[size(jacobian, 1)];
    input Real reference[size(jacobian, 1)];
    input Real free[size(mass, 1)];
    input Real tolerance = 1e-10;
    input Integer maxIterations = 24;
    input Real frictionLimit[size(reference, 1)] = zeros(size(reference, 1));
    input Real initialAcceleration[size(free, 1)] = free;
    input Real lineSearchTolerance = 1e-26;
    input Real scaledTolerance = 0;
    input Integer activeRows = size(reference, 1);
    output Real acceleration[size(free, 1)];
    output Real force[size(reference, 1)];
    output Boolean converged;
    output Integer steps;
  protected
    Real residual[size(reference, 1)];
    Real gradient[size(free, 1)];
    Real transition[size(reference, 1)];
    Real massCorrection[size(free, 1)];
    Real inertiaTrace;
    Real scale;
    Real scaledGradient;
    Real improvement;
    Real decrement;
    Real alpha;
    Boolean quadratic[size(reference, 1)];
    Boolean rowQuadratic;
    Boolean factorChanged;
    Integer rowChange[size(reference, 1)];
    Boolean factorValid;
    Real upper[size(free, 1), size(free, 1)];
    Real direction[size(free, 1)];
  algorithm
    transition := regularization .* frictionLimit;
    acceleration := initialAcceleration;
    residual := rowProduct(jacobian, acceleration, activeRows) - reference;
    massCorrection := mass * (acceleration - free);
    (force, gradient) := evaluate(jacobian, regularization, transition, massCorrection, residual, activeRows);
    inertiaTrace := sum(mass[i,i] for i in 1:size(mass, 1));
    scale := 0;
    steps := 0;
    improvement := 0;
    converged := false;
    if scaledTolerance > 0 then
      scale := 1 / inertiaTrace;
      scaledGradient := scale * sqrt(gradient * gradient);
      if scaledGradient < scaledTolerance then
        // The zero-step certificate uses the inertia as its preconditioner.
        direction := solveFactored(factorPositiveDefinite(mass), gradient);
        if max(0, 0.5 * scale * (gradient * direction)) < scaledTolerance then
          converged := true;
          return;
        end if;
      end if;
    end if;
    quadratic := fill(false, size(reference, 1));
    rowChange := fill(0, size(reference, 1));
    upper := zeros(size(free, 1), size(free, 1));
    for iteration in 0:maxIterations loop
      if scaledTolerance == 0 and
         (iteration == maxIterations or not (max(abs(gradient)) > tolerance)) then
        break;
      end if;
      factorChanged := false;
      for row in 1:size(reference, 1) loop
        if row > activeRows then
          break;
        end if;
        rowQuadratic := if transition[row] > 0 then abs(residual[row]) < transition[row] else residual[row] < 0;
        rowChange[row] := (if rowQuadratic then 1 else 0) - (if quadratic[row] then 1 else 0);
        factorChanged := factorChanged or rowChange[row] <> 0;
        quadratic[row] := rowQuadratic;
      end for;
      // Mass, row Jacobians and regularization stay fixed throughout one
      // solve. A row changes the Hessian only at a quadratic boundary.
      factorValid := iteration > 0;
      if factorValid and factorChanged then
        (upper, factorValid) := updateNewtonFactor(upper, jacobian, regularization, rowChange, activeRows);
      end if;
      if not factorValid then
        upper := factorNewtonMatrix(mass, jacobian, regularization, quadratic, activeRows);
      end if;
      direction := solveFactored(upper, -gradient);
      if scaledTolerance > 0 then
        scaledGradient := scale * sqrt(gradient * gradient);
        decrement := max(0, -0.5 * scale * (gradient * direction));
        converged := if iteration == 0 then
            scaledGradient < scaledTolerance and decrement < scaledTolerance
          else
            (improvement > 0 and improvement < scaledTolerance) or
            scaledGradient < scaledTolerance or decrement < scaledTolerance;
        if converged or iteration == maxIterations then
          return;
        end if;
      end if;
      (acceleration, residual, massCorrection, alpha, improvement) := newtonStep(
        mass, jacobian, regularization, frictionLimit, acceleration, direction, residual,
        massCorrection, lineSearchTolerance * inertiaTrace, activeRows);
      if scaledTolerance > 0 then
        if alpha == 0 then
          converged := true;
          return;
        end if;
        improvement := scale * improvement;
      end if;
      steps := steps + 1;
      (force, gradient) := evaluate(jacobian, regularization, transition, massCorrection, residual, activeRows);
    end for;
    // Check the returned state directly so rounding in the incremental
    // products cannot hide a failure to reach the requested tolerance.
    residual := rowProduct(jacobian, acceleration, activeRows) - reference;
    massCorrection := mass * (acceleration - free);
    (force, gradient) := evaluate(jacobian, regularization, transition, massCorrection, residual, activeRows);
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
  end solveFromAcceleration;

public
  function solveTwoBlocks "Use two inertia blocks when all constraints respect their boundary"
    input Integer split "Number of coordinates in the first block";
    input Integer secondRowCapacity "Maximum constraint rows to pack for the second block";
    input Real mass[:, size(mass, 1)];
    input Real jacobian[:, size(mass, 1)];
    input Real regularization[size(jacobian, 1)];
    input Real reference[size(jacobian, 1)];
    input Real free[size(mass, 1)];
    input Real frictionLimit[size(jacobian, 1)];
    input Real warmAcceleration[size(mass, 1)];
    input Real scaledTolerance = 0;
    output Real acceleration[size(free, 1)];
    output Real force[size(reference, 1)];
    output Boolean converged;
  protected
    Integer steps[2];
  algorithm
    (acceleration, force, converged, steps) := solveTwoBlocksWithStatistics(
      split, secondRowCapacity, mass, jacobian, regularization, reference, free, frictionLimit,
      warmAcceleration, scaledTolerance);
  end solveTwoBlocks;

  function solveTwoBlocksWithStatistics "Solve two blocks and report the Newton steps"
    input Integer split "Number of coordinates in the first block";
    input Integer secondRowCapacity "Maximum constraint rows to pack for the second block";
    input Real mass[:, size(mass, 1)];
    input Real jacobian[:, size(mass, 1)];
    input Real regularization[size(jacobian, 1)];
    input Real reference[size(jacobian, 1)];
    input Real free[size(mass, 1)];
    input Real frictionLimit[size(jacobian, 1)];
    input Real warmAcceleration[size(mass, 1)];
    input Real scaledTolerance = 0;
    output Real acceleration[size(free, 1)];
    output Real force[size(reference, 1)];
    output Boolean converged;
    output Integer steps[2] "Accepted Newton steps in each block";
  protected
    Integer dofs = size(mass, 1);
    Integer rows = size(jacobian, 1);
    Integer secondRows[secondRowCapacity];
    Boolean inSecondBlock[rows];
    Integer secondCount;
    Boolean separate;
    Boolean firstHasRows;
    Boolean warmSelected;
    Real firstInitialAcceleration[split];
    Real firstAcceleration[split];
    Real secondAcceleration[dofs - split];
    Real secondForce[secondRowCapacity];
    Boolean firstConverged;
    Boolean secondConverged;
    Integer firstSteps;
    Integer secondSteps;
  algorithm
    assert(split > 0 and split < dofs and secondRowCapacity > 0,
      "Contact block dimensions must allow both blocks and a nonempty row buffer");
    assert(scaledTolerance >= 0, "The scaled Newton tolerance must be nonnegative");
    separate := max(abs(mass[1:split, split+1:dofs])) == 0 and
      max(abs(mass[split+1:dofs, 1:split])) == 0;
    secondRows := fill(1, secondRowCapacity);
    secondCount := 0;
    firstHasRows := false;
    inSecondBlock := fill(false, rows);
    if separate then
      for row in 1:rows loop
        if max(abs(jacobian[row, split+1:dofs])) > 0 then
          if secondCount == secondRowCapacity or max(abs(jacobian[row, 1:split])) > 0 then
            separate := false;
            break;
          end if;
          secondCount := secondCount + 1;
          secondRows[secondCount] := row;
          inSecondBlock[row] := true;
        elseif not firstHasRows then
          firstHasRows := max(abs(jacobian[row, 1:split])) > 0;
        end if;
      end for;
    end if;
    // Choose the warm seed for the full system before dispatching islands.
    warmSelected := useWarmAcceleration(mass, jacobian, regularization, reference,
      free, frictionLimit, warmAcceleration);
    if not separate then
      (acceleration, force, converged, firstSteps) := solveFromAcceleration(
        mass, jacobian, regularization, reference, free, frictionLimit=frictionLimit,
        initialAcceleration=if warmSelected then warmAcceleration else free, scaledTolerance=scaledTolerance);
      steps := {firstSteps, 0};
      return;
    end if;

    // An unconstrained block starts at the free acceleration.
    firstInitialAcceleration := if warmSelected and firstHasRows then warmAcceleration[1:split] else free[1:split];
    (firstAcceleration, force, firstConverged, firstSteps) := solveFromAcceleration(
      mass[1:split, 1:split], jacobian[:, 1:split], regularization,
      {if inSecondBlock[row] then 0 else reference[row] for row in 1:rows},
      free[1:split], frictionLimit={if inSecondBlock[row] then 0 else frictionLimit[row] for row in 1:rows},
      initialAcceleration=firstInitialAcceleration, scaledTolerance=scaledTolerance);
    if secondCount > 0 then
      (secondAcceleration, secondForce, secondConverged, secondSteps) := solveFromAcceleration(
        mass[split+1:dofs, split+1:dofs],
        {{if i <= secondCount then jacobian[secondRows[i], j] else 0
          for j in split+1:dofs} for i in 1:secondRowCapacity},
        {if i <= secondCount then regularization[secondRows[i]] else 1 for i in 1:secondRowCapacity},
        {if i <= secondCount then reference[secondRows[i]] else 0 for i in 1:secondRowCapacity},
        free[split+1:dofs],
        frictionLimit={if i <= secondCount then frictionLimit[secondRows[i]] else 0 for i in 1:secondRowCapacity},
        initialAcceleration=if warmSelected then warmAcceleration[split+1:dofs] else free[split+1:dofs],
        scaledTolerance=scaledTolerance);
      for i in 1:secondCount loop
        force[secondRows[i]] := secondForce[i];
      end for;
    else
      secondAcceleration := free[split+1:dofs];
      secondConverged := true;
      secondSteps := 0;
    end if;
    acceleration := cat(1, firstAcceleration, secondAcceleration);
    converged := firstConverged and secondConverged;
    steps := {firstSteps, secondSteps};
  end solveTwoBlocksWithStatistics;

protected
  function useWarmAcceleration
    input Real mass[:, size(mass, 1)];
    input Real jacobian[:, size(mass, 1)];
    input Real regularization[size(jacobian, 1)];
    input Real reference[size(jacobian, 1)];
    input Real free[size(mass, 1)];
    input Real frictionLimit[size(reference, 1)];
    input Real warmAcceleration[size(free, 1)];
    input Integer activeRows = size(reference, 1);
    output Boolean selected;
  protected
    Real correction[size(free, 1)];
  algorithm
    for i in 1:size(reference, 1) loop
      if i > activeRows then
        break;
      end if;
      assert(regularization[i] > 0, "Constraint regularization must be positive");
      assert(frictionLimit[i] >= 0, "Dry friction limits must be nonnegative");
    end for;
    selected := false;
    correction := warmAcceleration - free;
    if max(abs(correction)) > 0 then
      selected := 0.5 * (correction * (mass * correction)) + penaltyDifference(
        rowProduct(jacobian, warmAcceleration, activeRows) - reference,
        rowProduct(jacobian, free, activeRows) - reference,
        regularization, regularization .* frictionLimit, activeRows) <= 0;
    end if;
  end useWarmAcceleration;

  function projectedResidual
    input Real residual;
    input Real transition "Positive for a dry friction row";
    output Real projected;
  algorithm
    projected := if transition > 0 then max(-transition, min(transition, residual)) else min(0, residual);
  end projectedResidual;

  function rowProduct "Multiply the active Jacobian rows independently"
    input Real jacobian[:, :];
    input Real motion[size(jacobian, 2)];
    input Integer activeRows;
    output Real product[size(jacobian, 1)];
  algorithm
    if activeRows == size(jacobian, 1) then
      product := jacobian * motion;
    else
      product := {if row <= activeRows then jacobian[row,:] * motion else 0
        for row in 1:size(jacobian, 1)};
    end if;
  end rowProduct;

  function penaltyDifference
    input Real candidate[:];
    input Real current[size(candidate, 1)];
    input Real regularization[size(candidate, 1)];
    input Real transition[size(candidate, 1)];
    input Integer activeRows;
    output Real difference;
  protected
    Real candidateProjection;
    Real currentProjection;
  algorithm
    difference := 0;
    for i in 1:size(candidate, 1) loop
      if i > activeRows then
        break;
      end if;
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
    input Integer activeRows;
    output Real force[size(residual, 1)];
    output Real gradient[size(massCorrection, 1)];
  protected
    Real generalizedForce;
  algorithm
    force := zeros(size(residual, 1));
    for i in 1:size(residual, 1) loop
      if i > activeRows then
        break;
      end if;
      force[i] := if transition[i] > 0 then -projectedResidual(residual[i], transition[i]) / regularization[i]
        else max(0, -residual[i] / regularization[i]);
    end for;
    for column in 1:size(jacobian, 2) loop
      generalizedForce := 0;
      for row in 1:size(jacobian, 1) loop
        if row > activeRows then
          break;
        end if;
        generalizedForce := generalizedForce + jacobian[row, column] * force[row];
      end for;
      gradient[column] := massCorrection[column] - generalizedForce;
    end for;
  end evaluate;

  function addQuadraticTerm "Accumulate one active row in the lower triangle"
    input Real previous[:,size(previous,1)];
    input Real jacobian[size(previous,1)];
    input Real regularization;
    output Real hessian[size(previous,1),size(previous,2)];
  protected
    Real updateEntry;
  algorithm
    hessian := previous;
    // Dry friction rows touch one coordinate and contact rows touch only
    // their ancestor chains. Skip zero rows before visiting the lower triangle.
    for left in 1:size(previous,1) loop
      if jacobian[left] <> 0 then
        for right in 1:left loop
          if jacobian[right] <> 0 then
            updateEntry := jacobian[left]*jacobian[right]/regularization;
            hessian[left,right] := hessian[left,right]+updateEntry;
          end if;
        end for;
      end if;
    end for;
  end addQuadraticTerm;

  function factorNewtonMatrix
    input Real mass[:, size(mass, 1)];
    input Real jacobian[:, size(mass, 1)];
    input Real regularization[size(jacobian, 1)];
    input Boolean quadratic[size(jacobian, 1)];
    input Integer activeRows;
    output Real upper[size(mass, 1), size(mass, 1)];
  protected
    Real hessian[size(mass, 1), size(mass, 2)];
  algorithm
    hessian := mass;
    for row in 1:size(quadratic,1) loop
      if row > activeRows then
        break;
      end if;
      if quadratic[row] then
        hessian := addQuadraticTerm(hessian,jacobian[row,:],regularization[row]);
      end if;
    end for;
    upper := factorPositiveDefinite(hessian);
  end factorNewtonMatrix;

  // Rank-one update equations adapted from MuJoCo 3.11.0, engine_util_solve.c.
  // Copyright 2021 DeepMind Technologies Limited
  // https://github.com/google-deepmind/mujoco/blob/b85fdca54f0e0038b804af146a0b4e94199e00d0/src/engine/engine_util_solve.c
  function updateRankOne "Apply a single signed row to a transposed Cholesky factor"
    input Real upper[:,size(upper,1)];
    input Real scaled[size(upper,1)] "Constraint row divided by the regularization scale";
    input Real change "Sign of the change in the active quadratic term";
    output Real factor[size(upper,1),size(upper,2)];
    output Boolean valid;
  protected
    Integer n = size(upper, 1);
    Real work[n];
    Real column[n];
    Real diagonal;
    Real pivot;
    Real ratio;
    Real inverseRatio;
    Real projection;
    Real entry;
  algorithm
    factor := upper;
    valid := true;
    work := scaled;
    for k in 1:n loop
      if work[k] <> 0 then
        // The factor stores each mathematical column as a contiguous
        // row so the updated slice can be written together.
        column := factor[k,:];
        diagonal := column[k];
        pivot := diagonal * diagonal + change * work[k] * work[k];
        if pivot < 1e-15 then
          valid := false;
          return;
        end if;
        column[k] := sqrt(pivot);
        ratio := column[k] / diagonal;
        inverseRatio := 1 / ratio;
        projection := work[k] / diagonal;
        for i in k+1:n loop
          entry := (column[i] + change * projection * work[i]) * inverseRatio;
          work[i] := ratio * work[i] - projection * entry;
          column[i] := entry;
        end for;
        factor[k,:] := column;
      end if;
    end for;
  end updateRankOne;

  function updateNewtonFactor "Add or subtract the quadratic term of each changed row"
    input Real upper[:, size(upper, 1)];
    input Real jacobian[:, size(upper, 1)];
    input Real regularization[size(jacobian, 1)];
    input Integer rowChange[size(jacobian, 1)];
    input Integer activeRows;
    output Real factor[size(upper, 1), size(upper, 2)];
    output Boolean valid;
  algorithm
    factor := upper;
    valid := true;
    for row in 1:size(jacobian, 1) loop
      if row > activeRows then
        break;
      end if;
      if rowChange[row] <> 0 then
        (factor,valid) := updateRankOne(factor,jacobian[row,:]*sqrt(1/regularization[row]),rowChange[row]);
        if not valid then
          return;
        end if;
      end if;
    end for;
  end updateNewtonFactor;

  function newtonStep
    input Real mass[:, size(mass, 1)];
    input Real jacobian[:, size(mass, 1)];
    input Real regularization[size(jacobian, 1)];
    input Real frictionLimit[size(jacobian, 1)];
    input Real acceleration[size(mass, 1)];
    input Real direction[size(mass, 1)];
    input Real residual[size(jacobian, 1)];
    input Real massCorrection[size(mass, 1)];
    input Real scaledLineTolerance;
    input Integer activeRows;
    output Real candidate[size(acceleration, 1)];
    output Real nextResidual[size(residual, 1)];
    output Real nextMassCorrection[size(mass, 1)];
    output Real alpha;
    output Real improvement;
  protected
    Real rowDirection[size(jacobian, 1)];
    Real massDirection[size(mass, 1)];
    Real curvature;
    Real directionNorm;
  algorithm
    directionNorm := sqrt(direction * direction);
    if directionNorm < 1e-15 then
      candidate := acceleration;
      nextResidual := residual;
      nextMassCorrection := massCorrection;
      alpha := 0;
      improvement := 0;
      return;
    end if;
    rowDirection := rowProduct(jacobian, direction, activeRows);
    massDirection := mass * direction;
    curvature := direction * massDirection;
    (alpha, improvement) := PrimalLineSearch.minimize(massCorrection * direction, curvature,
      residual, rowDirection, regularization, frictionLimit,
      scaledLineTolerance * directionNorm, activeRows=activeRows);
    candidate := acceleration + alpha * direction;
    nextResidual := residual + alpha * rowDirection;
    nextMassCorrection := massCorrection + alpha * massDirection;
  end newtonStep;

  function factorColumn "Build one column using the preceding columns of the transposed factor"
    input Real previous[:, size(previous, 1)];
    input Real row[size(previous,1)];
    input Integer i;
    input Real floor;
    output Real column[size(previous,1)];
  protected
    Real value;
  algorithm
    column := zeros(size(row,1));
    for j in 1:size(row,1) loop
      if j <= i then
        value := row[j];
        for k in 1:j-1 loop
          value := value - column[k] * (if j == i then column[k] else previous[k,j]);
        end for;
        if i == j then
          assert(value > floor, "Unilateral constraint Newton system requires positive-definite mass");
          column[i] := sqrt(value);
        else
          column[j] := value / previous[j,j];
        end if;
      end if;
    end for;
  end factorColumn;

  function factorPositiveDefinite "Factor the lower triangle and return the transposed factor"
    input Real matrix[:, size(matrix, 1)];
    output Real upper[size(matrix, 1), size(matrix, 1)];
  protected
    Real scale;
    Real workingEpsilon;
    Real one;
    Real floor;
  algorithm
    upper := zeros(size(matrix, 1), size(matrix, 1));
    scale := 1.0e-30;
    for i in 1:size(matrix, 1) loop
      scale := max(scale, abs(matrix[i,i]));
    end for;
    one := scale / scale;
    workingEpsilon := 1;
    for bit in 1:60 loop
      if one + 0.5 * workingEpsilon > one then
        workingEpsilon := 0.5 * workingEpsilon;
      end if;
    end for;
    floor := size(matrix, 1) * workingEpsilon * scale;
    for i in 1:size(matrix, 1) loop
      upper[:,i] := factorColumn(upper,matrix[i,:],i,floor);
    end for;
  end factorPositiveDefinite;

  function solveFactored "Substitute with the current transposed Cholesky factor"
    input Real upper[:, size(upper, 1)];
    input Real rhs[size(upper, 1)];
    output Real solution[size(rhs, 1)];
  protected
    Real value;
  algorithm
    solution := rhs;
    for i in 1:size(rhs, 1) loop
      value := solution[i];
      for k in 1:i-1 loop
        value := value - upper[k,i] * solution[k];
      end for;
      solution[i] := value / upper[i,i];
    end for;
    for i in size(rhs, 1):-1:1 loop
      value := solution[i];
      for k in i+1:size(rhs, 1) loop
        value := value - upper[i,k] * solution[k];
      end for;
      solution[i] := value / upper[i,i];
    end for;
  end solveFactored;

  annotation(Documentation(info="<html>
<p>Use
<a href=\"modelica://Rumoca.Collision.UnilateralSolver.solveWithStatistics\">solveWithStatistics</a>
to inspect both constraint forces and the number of accepted Newton steps. Supply a
symmetric positive-definite generalized mass matrix, a row Jacobian, positive
regularization and the acceleration without constraints. Check <code>converged</code>
separately from the step count.</p>
</html>"));
end UnilateralSolver;
