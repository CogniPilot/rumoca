// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package Primal "Native primal solver operations for scalar constraint rows"
  import Rumoca.Benchmarks.MuJoCo.ConstraintState;
  import Rumoca.Benchmarks.MuJoCo.Native.BLAS;
  import Rumoca.Benchmarks.MuJoCo.Native.Cholesky;
  import Rumoca.Benchmarks.MuJoCo.Native.LineSearch;

  type Method = enumeration(
      Newton "Primal Newton",
      ConjugateGradient "Primal conjugate gradient",
      ProjectedGaussSeidel "Dual projected Gauss–Seidel")
    "Native benchmark solver method";

  function constraints "Compute row force, state, and cost in native constraint order"
    input Real residual[:] "Constraint acceleration minus reference";
    input Real inverseRegularization[size(residual, 1)] "Native D";
    input Real regularization[size(residual, 1)] "Native R";
    input Real frictionLoss[size(residual, 1)];
    input Integer equalities "Number of leading equality rows";
    input Integer frictionRows "Number of friction rows after the equalities";
    input Boolean elliptic = false;
    input Real friction[max(1, size(residual, 1) - 1)] = zeros(max(1, size(residual, 1) - 1));
    input Real mu = 0;
    input Integer activeRows = size(residual, 1);
    input Integer layout[:] = fill(0, 0);
    input Real blockFriction[size(layout, 1), 5] = zeros(size(layout, 1), 5);
    input Real blockMu[size(layout, 1)] = zeros(size(layout, 1));
    output Real force[size(residual, 1)];
    output Integer state[size(residual, 1)];
    output Real cost;
  protected
    Integer coneState, width, target;
    Real blockForce[6];
  algorithm
    if elliptic and activeRows > 0 then
      (force, coneState, cost) := EllipticCone.update(residual, inverseRegularization, friction, mu);
      state := fill(coneState, size(residual, 1));
    else
      cost := 0;
      force := zeros(size(residual, 1));
      state := fill(ConstraintState.Satisfied, size(residual, 1));
      for row in 1:size(residual, 1) loop
        if row > activeRows then
          break;
        end if;
        width := if size(layout, 1) == 0 then 0 else layout[row];
        if width > 0 then
          (blockForce, coneState, cost) := EllipticCone.update(ConeLayout.gather(residual, row, width),
            ConeLayout.gather(inverseRegularization, row, width), blockFriction[row, :], blockMu[row], width, cost);
          for axis in 1:6 loop
            if axis > width then
              break;
            end if;
            target := row + axis - 1;
            force[target] := blockForce[axis];
            state[target] := coneState;
          end for;
        elseif width == 0 then
          (force[row], state[row], cost) := scalarConstraint(residual[row], inverseRegularization[row],
            regularization[row], frictionLoss[row], row <= equalities, row <= equalities + frictionRows, cost);
        end if;
      end for;
    end if;
  end constraints;

  function scalarConstraint "Accumulate one native equality, friction, or unilateral row"
    input Real residual, inverseRegularization, regularization, frictionLoss;
    input Boolean equality, bilateral;
    input Real costAtStart;
    output Real force;
    output Integer state;
    output Real cost;
  algorithm
    cost := costAtStart;
    if not bilateral and residual >= 0 then
      force := 0;
      state := ConstraintState.Satisfied;
    elseif bilateral and not equality and residual <= (-regularization)*frictionLoss then
      force := frictionLoss;
      state := ConstraintState.LinearNegative;
      cost := cost + ((-0.5*regularization)*frictionLoss*frictionLoss - frictionLoss*residual);
    elseif bilateral and not equality and residual >= regularization*frictionLoss then
      force := -frictionLoss;
      state := ConstraintState.LinearPositive;
      cost := cost + ((-0.5*regularization)*frictionLoss*frictionLoss + frictionLoss*residual);
    else
      force := (-inverseRegularization)*residual;
      state := ConstraintState.Quadratic;
      cost := cost + 0.5*inverseRegularization*residual*residual;
    end if;
  end scalarConstraint;

  function point "Evaluate a primal point using the maintained mass and constraint products"
    input Real jacobian[:, :];
    input Real acceleration[size(jacobian, 2)];
    input Real smoothAcceleration[size(acceleration, 1)];
    input Real smoothForce[size(acceleration, 1)];
    input Real massAcceleration[size(acceleration, 1)] "Current mass times acceleration";
    input Real residual[size(jacobian, 1)] "Current Jacobian times acceleration minus reference";
    input Real inverseRegularization[size(residual, 1)];
    input Real regularization[size(residual, 1)];
    input Real frictionLoss[size(residual, 1)];
    input Integer equalities;
    input Integer frictionRows;
    input Boolean elliptic = false;
    input Real friction[max(1, size(residual, 1) - 1)] = zeros(max(1, size(residual, 1) - 1));
    input Real mu = 0;
    input Integer activeRows = size(residual, 1);
    input Integer layout[:] = fill(0, 0);
    input Real blockFriction[size(layout, 1), 5] = zeros(size(layout, 1), 5);
    input Real blockMu[size(layout, 1)] = zeros(size(layout, 1));
    output Real force[size(residual, 1)];
    output Integer state[size(residual, 1)];
    output Real generalizedForce[size(acceleration, 1)];
    output Real gradient[size(acceleration, 1)];
    output Real cost;
    output Real gaussCost;
  protected
    Real correction;
  algorithm
    (force, state, cost) := constraints(residual, inverseRegularization, regularization,
      frictionLoss, equalities, frictionRows, elliptic, friction, mu, activeRows, layout, blockFriction, blockMu);
    generalizedForce := BLAS.transposeMultiply(jacobian, force, activeRows);
    gaussCost := 0;
    for axis in 1:size(acceleration, 1) loop
      correction := massAcceleration[axis] - smoothForce[axis];
      gaussCost := gaussCost + 0.5*correction*(acceleration[axis] - smoothAcceleration[axis]);
      gradient[axis] := correction - generalizedForce[axis];
    end for;
    cost := cost + gaussCost;
  end point;

  function warmStart "Choose the lower-cost acceleration for the first primal iterate"
    input Real massValues[:];
    input Integer massColumns[size(massValues, 1)];
    input Integer massRowEnd[:];
    input Real jacobian[:, size(massRowEnd, 1)];
    input Real smoothAcceleration[size(massRowEnd, 1)];
    input Real previousAcceleration[size(massRowEnd, 1)];
    input Real reference[size(jacobian, 1)];
    input Real smoothResidual[size(jacobian, 1)] "Native efc_b from the smooth acceleration";
    input Real inverseRegularization[size(jacobian, 1)];
    input Real regularization[size(jacobian, 1)];
    input Real frictionLoss[size(jacobian, 1)];
    input Integer equalities;
    input Integer frictionRows;
    input Boolean enabled = true;
    input Boolean elliptic = false;
    input Real friction[max(1, size(jacobian, 1) - 1)] = zeros(max(1, size(jacobian, 1) - 1));
    input Real mu = 0;
    input Integer activeRows = size(jacobian, 1);
    input Integer layout[:] = fill(0, 0);
    input Real blockFriction[size(layout, 1), 5] = zeros(size(layout, 1), 5);
    input Real blockMu[size(layout, 1)] = zeros(size(layout, 1));
    output Real acceleration[size(massRowEnd, 1)];
  protected
    Real residual[size(jacobian, 1)];
    Real change[size(massRowEnd, 1)];
    Real massChange[size(massRowEnd, 1)];
    Real warmCost;
    Real smoothCost;
  algorithm
    acceleration := smoothAcceleration;
    if enabled then
      residual := BLAS.residual(jacobian, previousAcceleration, reference, activeRows);
      (,, warmCost) := constraints(residual, inverseRegularization, regularization,
        frictionLoss, equalities, frictionRows, elliptic, friction, mu, activeRows, layout, blockFriction, blockMu);
      change := previousAcceleration - smoothAcceleration;
      massChange := BLAS.symmetricMultiply(massValues, massColumns, massRowEnd, change);
      warmCost := warmCost + 0.5*BLAS.dot(change, massChange, size(change, 1));
      (,, smoothCost) := constraints(smoothResidual, inverseRegularization, regularization,
        frictionLoss, equalities, frictionRows, elliptic, friction, mu, activeRows, layout, blockFriction, blockMu);
      if not (warmCost > smoothCost) then
        acceleration := previousAcceleration;
      end if;
    end if;
  end warmStart;

  function hessian "Assemble the lower triangle of the native quadratic Hessian"
    input Real massValues[:];
    input Integer massColumns[size(massValues, 1)];
    input Integer massRowEnd[:];
    input Real jacobian[:, size(massRowEnd, 1)];
    input Real inverseRegularization[size(jacobian, 1)];
    input Integer state[size(jacobian, 1)];
    output Real H[size(massRowEnd, 1), size(massRowEnd, 1)];
  protected
    Integer n = size(massRowEnd, 1);
    Integer previousEnd = 0;
    Integer entry;
    Real weighted;
  algorithm
    H := zeros(n, n);
    for row in 1:size(jacobian, 1) loop
      if state[row] == ConstraintState.Quadratic and inverseRegularization[row] <> 0 then
        for axis in 1:n loop
          if jacobian[row, axis] <> 0 then
            weighted := jacobian[row, axis]*inverseRegularization[row];
            for column in 1:axis loop
              H[axis, column] := H[axis, column] + jacobian[row, column]*weighted;
            end for;
          end if;
        end for;
      end if;
    end for;
    for row in 1:n loop
      for offset in 1:size(massValues, 1) loop
        entry := previousEnd + offset;
        if entry > massRowEnd[row] then
          break;
        end if;
        H[row, massColumns[entry]] := H[row, massColumns[entry]] + massValues[entry];
      end for;
      previousEnd := massRowEnd[row];
    end for;
  end hessian;

  function newtonFactor "Select the quadratic or cone-inclusive native Hessian factor"
    input Real H[:, size(H, 1)];
    input Real baseFactor[size(H, 1), size(H, 1)];
    input Real jacobian[:, size(H, 1)];
    input Real residual[size(jacobian, 1)], friction[max(1, size(jacobian, 1) - 1)], mu;
    input Real inverseRegularization[size(jacobian, 1)];
    input Integer state[size(jacobian, 1)];
    input Boolean elliptic, fold;
    output Real L[size(H, 1), size(H, 1)];
    output Integer rank;
  algorithm
    if elliptic and state[1] == ConstraintState.Cone then
      (L, rank) := DenseConeHessian.factor(H, baseFactor, jacobian, residual, friction, mu,
        inverseRegularization[1], fold);
    else
      L := baseFactor;
      rank := size(H, 1);
    end if;
  end newtonFactor;

  function updateEllipticFactor "Update the retained quadratic Hessian and current cone factor"
    input Real H[:, size(H, 1)];
    input Real baseFactor[size(H, 1), size(H, 1)];
    input Real massValues[:];
    input Integer massColumns[size(massValues, 1)], massRowEnd[size(H, 1)];
    input Real jacobian[:, size(H, 1)];
    input Real residual[size(jacobian, 1)], friction[max(1, size(jacobian, 1) - 1)], mu;
    input Real inverseRegularization[size(jacobian, 1)];
    input Integer state[size(jacobian, 1)], previousState;
    input Integer factorCost, quadraticCost, priorDowndates;
    input Boolean previouslyFolded, foldCone;
    output Real updatedH[size(H, 1), size(H, 1)], updatedBaseFactor[size(H, 1), size(H, 1)];
    output Real factor[size(H, 1), size(H, 1)];
    output Boolean fold;
    output Integer downdates;
  protected
    Boolean changedQuadratic, added, rebuild, refactor;
    Integer rank;
  algorithm
    updatedH := H;
    updatedBaseFactor := baseFactor;
    changedQuadratic := (previousState == ConstraintState.Quadratic) <> (state[1] == ConstraintState.Quadratic);
    added := state[1] == ConstraintState.Quadratic;
    downdates := priorDowndates + (if changedQuadratic and not added then size(jacobian, 1) else 0);
    rebuild := downdates >= 32;
    refactor := previouslyFolded or (changedQuadratic and 10*quadraticCost > factorCost);
    fold := foldCone and state[1] == ConstraintState.Cone;
    if changedQuadratic and not rebuild then
      for row in 1:size(jacobian, 1) loop
        updatedH := DenseConeHessian.addQuadraticRow(updatedH, jacobian[row, :],
          if added then inverseRegularization[row] else -inverseRegularization[row]);
        if not fold and not refactor then
          (updatedBaseFactor, rank) := Cholesky.update(updatedBaseFactor,
            jacobian[row, :]*sqrt(inverseRegularization[row]), added);
          if rank < size(H, 1) then
            rebuild := true;
            break;
          end if;
        end if;
      end for;
    end if;
    if not fold and refactor and not rebuild then
      (updatedBaseFactor, rank) := Cholesky.factor(updatedH);
      rebuild := rank < size(H, 1) and downdates > 0;
    end if;
    factor := updatedBaseFactor;
    if not rebuild then
      (factor, rank) := newtonFactor(updatedH, updatedBaseFactor, jacobian, residual, friction, mu,
        inverseRegularization, state, true, fold);
      rebuild := fold and rank < size(H, 1) and downdates > 0;
    end if;
    if rebuild then
      updatedH := hessian(massValues, massColumns, massRowEnd, jacobian, inverseRegularization, state);
      downdates := 0;
      if not fold then
        (updatedBaseFactor,) := Cholesky.factor(updatedH);
      end if;
      (factor,) := newtonFactor(updatedH, updatedBaseFactor, jacobian, residual, friction, mu,
        inverseRegularization, state, true, fold);
    end if;
  end updateEllipticFactor;

  function updateBlocksFactor "Keep the native quadratic base and the current multi-cone factor"
    input Real H[:, size(H, 1)], baseFactor[size(H, 1), size(H, 1)];
    input Real massValues[:];
    input Integer massColumns[size(massValues, 1)], massRowEnd[size(H, 1)];
    input Real jacobian[:, size(H, 1)], residual[size(jacobian, 1)], inverseRegularization[size(jacobian, 1)];
    input Integer layout[size(jacobian, 1)], state[size(jacobian, 1)], previousState[size(jacobian, 1)];
    input Real friction[size(jacobian, 1), 5], mu[size(jacobian, 1)];
    input Integer factorCost, priorDowndates;
    input Boolean previouslyFolded;
    output Real updatedH[size(H, 1), size(H, 1)], updatedBase[size(H, 1), size(H, 1)];
    output Real factor[size(H, 1), size(H, 1)];
    output Boolean fold;
    output Integer downdates;
  protected
    Boolean changed[size(jacobian, 1)], anyChange, added, refactor, rebuild;
    Integer updateCost, rank;
    Real weight;
  algorithm
    updatedH := H;
    updatedBase := baseFactor;
    downdates := priorDowndates;
    updateCost := 0;
    anyChange := false;
    for row in 1:size(jacobian, 1) loop
      anyChange := anyChange or state[row] <> previousState[row];
      changed[row] := (state[row] == ConstraintState.Quadratic) <> (previousState[row] == ConstraintState.Quadratic);
      if changed[row] then
        updateCost := updateCost + DenseConeHessian.updateCost({jacobian[row, :]});
        downdates := downdates + (if state[row] == ConstraintState.Quadratic then 0 else 1);
      end if;
    end for;
    rebuild := downdates >= 32;
    refactor := previouslyFolded or 10*updateCost > factorCost;
    fold := if anyChange then DenseConeHessian.foldFaster(jacobian, layout, state, factorCost) else previouslyFolded;
    if not rebuild then
      for row in 1:size(jacobian, 1) loop
        if changed[row] then
          added := state[row] == ConstraintState.Quadratic;
          weight := if added then inverseRegularization[row] else -inverseRegularization[row];
          updatedH := DenseConeHessian.addQuadraticRow(updatedH, jacobian[row, :], weight);
          if not fold and not refactor then
            (updatedBase, rank) := Cholesky.update(updatedBase,
              jacobian[row, :]*sqrt(inverseRegularization[row]), added);
            if rank < size(H, 1) then
              rebuild := true;
              break;
            end if;
          end if;
        end if;
      end for;
    end if;
    if not fold and refactor and not rebuild then
      (updatedBase, rank) := Cholesky.factor(updatedH);
      rebuild := rank < size(H, 1) and downdates > 0;
    end if;
    factor := updatedBase;
    if not rebuild then
      (factor, rank) := DenseConeHessian.factorBlocks(updatedH, updatedBase, jacobian, residual,
        inverseRegularization, layout, state, friction, mu, fold);
      rebuild := fold and rank < size(H, 1) and downdates > 0;
    end if;
    if rebuild then
      updatedH := hessian(massValues, massColumns, massRowEnd, jacobian, inverseRegularization, state);
      downdates := 0;
      fold := DenseConeHessian.foldFaster(jacobian, layout, state, factorCost);
      if not fold then
        (updatedBase,) := Cholesky.factor(updatedH);
      end if;
      (factor,) := DenseConeHessian.factorBlocks(updatedH, updatedBase, jacobian, residual,
        inverseRegularization, layout, state, friction, mu, fold);
    end if;
  end updateBlocksFactor;

  function conjugateDirection "Apply the native preconditioned Hager-Zhang direction update"
    input Real direction[:];
    input Real gradient[size(direction, 1)], previousGradient[size(direction, 1)];
    input Real preconditioned[size(direction, 1)], previousPreconditioned[size(direction, 1)];
    output Real nextDirection[size(direction, 1)];
  protected
    Real change[size(direction, 1)];
    Real preconditionedChange[size(direction, 1)];
    Real directionChange, changeSquared, changeGradient, directionGradient;
    Real betaHZ, directionNorm, gradientNorm, lowerBound, beta;
  algorithm
    change := gradient - previousGradient;
    preconditionedChange := preconditioned - previousPreconditioned;
    directionChange := BLAS.dot(direction, change);
    if directionChange < 1e-15 then
      beta := 0;
    else
      changeSquared := BLAS.dot(change, preconditionedChange);
      changeGradient := BLAS.dot(change, preconditioned);
      directionGradient := BLAS.dot(direction, gradient);
      betaHZ := (changeGradient - 2*(changeSquared/directionChange)*directionGradient)/directionChange;
      directionNorm := sqrt(BLAS.dot(direction, direction));
      gradientNorm := sqrt(BLAS.dot(gradient, gradient));
      lowerBound := -1.0/max(1e-15, directionNorm*min(0.01, gradientNorm));
      beta := max(lowerBound, betaHZ);
    end if;
    nextDirection := (-preconditioned) + direction*beta;
  end conjugateDirection;

  function solve "Run native dense Newton or conjugate gradient for the selected rows"
    input Real massValues[:] "Packed lower-triangle inertia";
    input Integer massColumns[size(massValues, 1)];
    input Integer massRowEnd[:];
    input Real massFactor[size(massValues, 1)] "Native L-transpose D L inertia factor";
    input Real inverseMassDiagonal[size(massRowEnd, 1)];
    input Real jacobian[:, size(massRowEnd, 1)];
    input Real smoothAcceleration[size(massRowEnd, 1)];
    input Real smoothForce[size(massRowEnd, 1)];
    input Real previousAcceleration[size(massRowEnd, 1)];
    input Real reference[size(jacobian, 1)];
    input Real smoothResidual[size(jacobian, 1)] "Residual supplied by smooth dynamics";
    input Real inverseRegularization[size(jacobian, 1)];
    input Real regularization[size(jacobian, 1)];
    input Real tolerance = 1e-8;
    input Real searchTolerance = 0.01 "Multiplier of the solver tolerance";
    input Integer iterationLimit = 100;
    input Integer evaluationLimit = 50;
    input Boolean enableWarmStart = true;
    input Boolean elliptic = false;
    input Real friction[max(1, size(jacobian, 1) - 1)] = zeros(max(1, size(jacobian, 1) - 1));
    input Real mu = 0;
    input Boolean useNewton = true;
    input Integer activeRows(min = 0, max = size(jacobian, 1)) = size(jacobian, 1)
      "Length of the packed active row prefix";
    input Integer equalities = 0 "Number of leading equality rows";
    input Integer frictionRows = 0 "Number of dry-friction rows after the equalities";
    input Real frictionLoss[size(jacobian, 1)] = zeros(size(jacobian, 1));
    input Integer sweepCapacity = iterationLimit "Structural bound for the iteration count";
    input Integer coneWidth[:] = fill(0, 0) "Width at each cone's normal row, zero elsewhere";
    input Real blockFriction[size(jacobian, 1), 5] = zeros(size(jacobian, 1), 5);
    input Real blockMu[size(jacobian, 1)] = zeros(size(jacobian, 1));
    output Real acceleration[size(massRowEnd, 1)];
    output Real force[size(jacobian, 1)];
    output Real generalizedForce[size(massRowEnd, 1)];
    output Integer iterations;
    output Integer state[size(jacobian, 1)];
  protected
    Integer n = size(massRowEnd, 1);
    Integer rows = size(jacobian, 1);
    Integer layout[rows], lineBatches[rows], unilateralEnd;
    Real ma[n];
    Real residual[rows];
    Real gradient[n];
    Integer oldState[rows];
    Real trace;
    Real scale;
    Real preconditioned[n];
    Real previousGradient[n], previousPreconditioned[n];
    Real direction[n];
    Real md[n];
    Real jd[rows];
    Real searchNorm;
    Real alpha;
    Real improvement;
    Real scaledGradient;
    Real decrement;
    Real factor[n, n] = zeros(n, n);
    Real H[n, n] = zeros(n, n);
    Real baseFactor[n, n] = zeros(n, n);
    Integer rank;
    Boolean smallGradient, converged, mixedCones;
    Real linearCoefficient, quadraticCoefficient, slopeTolerance;
    Integer factorCost = 0, quadraticCost = 0, downdates = 0;
    Boolean foldCone = false, fold = false;
  algorithm
    assert(equalities >= 0 and frictionRows >= 0 and equalities + frictionRows <= activeRows
      and activeRows <= rows, "Invalid native constraint prefix");
    assert(not elliptic or (equalities + frictionRows == 0 and size(coneWidth, 1) == 0),
      "The single-cone entry expects only its cone rows");
    assert(iterationLimit >= 0 and iterationLimit <= sweepCapacity, "Primal iteration limit exceeds its capacity");
    iterations := 0;
    acceleration := smoothAcceleration;
    force := zeros(rows);
    generalizedForce := zeros(n);
    state := fill(ConstraintState.Satisfied, rows);
    if size(coneWidth, 1) == 0 then
      layout := fill(0, rows);
      lineBatches := fill(0, rows);
      unilateralEnd := activeRows;
    else
      assert(size(coneWidth, 1) == rows, "The cone layout must cover the constraint rows");
      (layout,,lineBatches,unilateralEnd) := ConeLayout.organize(coneWidth, activeRows, equalities + frictionRows);
    end if;
    mixedCones := unilateralEnd < activeRows;
    if rows > 0 then
      acceleration := warmStart(massValues, massColumns, massRowEnd, jacobian,
        smoothAcceleration, previousAcceleration, reference, smoothResidual,
        inverseRegularization, regularization, frictionLoss, equalities, frictionRows, enableWarmStart and activeRows > 0,
        elliptic, friction, mu, activeRows, layout, blockFriction, blockMu);
      ma := BLAS.symmetricMultiply(massValues, massColumns, massRowEnd, acceleration);
      residual := BLAS.residual(jacobian, acceleration, reference, activeRows);
      (force, state, generalizedForce, gradient,,) := point(jacobian, acceleration,
        smoothAcceleration, smoothForce, ma, residual, inverseRegularization,
        regularization, frictionLoss, equalities, frictionRows, elliptic, friction, mu, activeRows, layout,
        blockFriction, blockMu);

      trace := 0;
      for axis in 1:n loop
        trace := trace + massValues[massRowEnd[axis]];
      end for;
      scale := 1/max(1e-15, trace);
      preconditioned := BLAS.solveLD(massFactor, massColumns, massRowEnd, inverseMassDiagonal, gradient);
      smallGradient := scale*sqrt(BLAS.dot(gradient, gradient, n)) < tolerance;
      decrement := max(0, 0.5*scale*BLAS.dot(gradient, preconditioned, n));
      converged := activeRows == 0 or (decrement < tolerance and (not useNewton or smallGradient));
      if useNewton and not converged then
        H := hessian(massValues, massColumns, massRowEnd, jacobian, inverseRegularization, state);
        factorCost := div(n*(n + 1)*(2*n + 1), 6);
        if elliptic then
          foldCone := 10*(rows - 1)*DenseConeHessian.updateCost(jacobian) > factorCost;
          for row in 1:rows loop
            quadraticCost := quadraticCost + DenseConeHessian.updateCost({jacobian[row, :]});
          end for;
        end if;
        fold := if mixedCones then DenseConeHessian.foldFaster(jacobian, layout, state, factorCost)
          else foldCone and state[1] == ConstraintState.Cone;
        if not fold then
          (baseFactor,) := Cholesky.factor(H);
        end if;
        if mixedCones then
          (factor,) := DenseConeHessian.factorBlocks(H, baseFactor, jacobian, residual,
            inverseRegularization, layout, state, blockFriction, blockMu, fold);
        else
          (factor,) := newtonFactor(H, baseFactor, jacobian, residual, friction, mu,
            inverseRegularization, state, elliptic, fold);
        end if;
        preconditioned := Cholesky.solveFactored(factor, gradient);
        decrement := max(0, 0.5*scale*BLAS.dot(gradient, preconditioned, n));
        converged := smallGradient and decrement < tolerance;
      end if;
      if not converged then
        direction := preconditioned*(-1);
        for iteration in 1:sweepCapacity loop
          if iteration > iterationLimit then
            break;
          end if;
          searchNorm := sqrt(BLAS.dot(direction, direction, n));
          if searchNorm < 1e-15 then
            break;
          end if;
          md := BLAS.symmetricMultiply(massValues, massColumns, massRowEnd, direction);
          jd := BLAS.multiply(jacobian, direction, activeRows);
          linearCoefficient := BLAS.dot(direction, ma, n) - BLAS.dot(smoothForce, direction, n);
          quadraticCoefficient := 0.5*BLAS.dot(direction, md, n);
          slopeTolerance := (tolerance*searchTolerance)*searchNorm/scale;
          if elliptic then
            (alpha, improvement,) := LineSearch.minimizeElliptic(residual, jd, inverseRegularization, friction,
              mu, linearCoefficient, quadraticCoefficient, slopeTolerance, evaluationLimit);
          elseif mixedCones then
            (alpha, improvement,) := LineSearch.minimizeMixed(residual, jd, inverseRegularization, regularization,
              frictionLoss, equalities, frictionRows, activeRows, unilateralEnd, layout, lineBatches,
              blockFriction, blockMu, linearCoefficient, quadraticCoefficient, slopeTolerance, evaluationLimit);
          else
            (alpha, improvement,) := LineSearch.minimize(residual, jd, inverseRegularization, linearCoefficient,
              quadraticCoefficient, slopeTolerance, evaluationLimit, activeRows, equalities, frictionRows,
              regularization, frictionLoss);
          end if;
          if alpha == 0 then
            break;
          end if;

          acceleration := acceleration + direction*alpha;
          ma := ma + md*alpha;
          residual := residual + jd*alpha;
          oldState := state;
          previousGradient := gradient;
          previousPreconditioned := preconditioned;
          (force, state, generalizedForce, gradient,,) := point(jacobian, acceleration,
            smoothAcceleration, smoothForce, ma, residual, inverseRegularization,
            regularization, frictionLoss, equalities, frictionRows, elliptic, friction, mu, activeRows, layout,
            blockFriction, blockMu);
          if useNewton then
            if elliptic then
              (H, baseFactor, factor, fold, downdates) := updateEllipticFactor(H, baseFactor,
                massValues, massColumns, massRowEnd, jacobian, residual, friction, mu, inverseRegularization,
                state, oldState[1], factorCost, quadraticCost, downdates, fold, foldCone);
            elseif mixedCones then
              (H, baseFactor, factor, fold, downdates) := updateBlocksFactor(H, baseFactor, massValues,
                massColumns, massRowEnd, jacobian, residual, inverseRegularization, layout, state, oldState,
                blockFriction, blockMu, factorCost, downdates, fold);
            else
              for row in 1:rows loop
                if row > activeRows then
                  break;
                end if;
                if (oldState[row] == ConstraintState.Quadratic) <> (state[row] == ConstraintState.Quadratic) then
                  (factor, rank) := Cholesky.update(factor,
                    jacobian[row, :]*sqrt(inverseRegularization[row]), state[row] == ConstraintState.Quadratic);
                  if rank < n then
                    (factor,) := Cholesky.factor(hessian(massValues, massColumns, massRowEnd,
                      jacobian, inverseRegularization, state));
                    break;
                  end if;
                end if;
              end for;
            end if;
            preconditioned := Cholesky.solveFactored(factor, gradient);
            decrement := max(0, 0.5*scale*BLAS.dot(gradient, preconditioned, n));
          else
            preconditioned := BLAS.solveLD(massFactor, massColumns, massRowEnd, inverseMassDiagonal, gradient);
          end if;
          improvement := scale*improvement;
          scaledGradient := scale*sqrt(BLAS.dot(gradient, gradient, n));
          iterations := iteration;
          if (improvement > 0 and improvement < tolerance) or scaledGradient < tolerance
            or (useNewton and decrement < tolerance) then
            break;
          end if;
          if useNewton then
            direction := preconditioned*(-1);
          else
            direction := conjugateDirection(direction, gradient, previousGradient, preconditioned, previousPreconditioned);
          end if;
        end for;
      end if;
    end if;
    annotation(Documentation(info = "<html>
<p>Solves a dense-Jacobian problem with scalar rows and optional
elliptic contact blocks. Packed inertia rows and their factor are the inputs
from smooth dynamics. The acceleration, mass product and constraint
residual advance together after every accepted line search.</p>
<p>Supply equalities and dry-friction rows first, then unilateral rows and
complete elliptic blocks in their issued order. Set <code>coneWidth</code>
at the normal row of each elliptic block.</p>
</html>"));
  end solve;

  annotation(Documentation(info = "<html>
<p>Primal arithmetic for equality, dry-friction and unilateral rows in
MuJoCo's native dense-Jacobian solver. The mass uses packed lower-triangle
rows. Supply both regularization and inverse regularization from contact
preparation. The solver uses both values directly.</p>
<p>The matrix products, costs, and gradient follow
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_solver.c\">the native solver</a>
with binary64 arithmetic and separate product and sum rounding.</p>
</html>"));
end Primal;
