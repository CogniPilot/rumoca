// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package PGS "Native projected Gauss–Seidel constraint solver"
  function projectMetric "Form the dense projected inertia with diagonal regularization"
    input Real factor[:] "Packed L-transpose D L inertia factor";
    input Integer columns[size(factor, 1)];
    input Integer rowEnd[:];
    input Real jacobian[:, size(rowEnd, 1)];
    input Real regularization[size(jacobian, 1)];
    input Integer activeRows = size(jacobian, 1);
    output Real metric[size(jacobian, 1), size(jacobian, 1)];
    output Real projectedRows[size(jacobian, 1), size(jacobian, 2)];
  protected
    Integer rows = size(jacobian, 1);
    Real scale[size(rowEnd, 1)];
    Real value;
  algorithm
    metric := zeros(rows, rows);
    projectedRows := zeros(rows, size(rowEnd, 1));
    if activeRows > 0 then
      scale := {1/sqrt(factor[rowEnd[axis]]) for axis in 1:size(rowEnd, 1)};
      for row in 1:rows loop
        if row > activeRows then
          break;
        end if;
        projectedRows[row, :] := BLAS.solveUpperUnit(factor, columns, rowEnd, jacobian[row, :]) .* scale;
      end for;
      for row in 1:rows loop
        if row > activeRows then
          break;
        end if;
        for column in 1:row loop
          value := 0;
          // Each Gram entry accumulates in increasing inertia coordinate order.
          for axis in 1:size(rowEnd, 1) loop
            value := value + projectedRows[column, axis]*projectedRows[row, axis];
          end for;
          metric[row, column] := value;
          metric[column, row] := value;
        end for;
        metric[row, row] := metric[row, row] + regularization[row];
      end for;
    end if;
  end projectMetric;

  function solvePrepared "Replay warm start, PGS, and the dual finish for prepared constraint rows"
    input Real metric[:, size(metric, 1)];
    input Real jacobian[size(metric, 1), :];
    input Real reference[size(jacobian, 1)], smoothResidual[size(jacobian, 1)];
    input Real inverseRegularization[size(jacobian, 1)], regularization[size(jacobian, 1)];
    input Real frictionLoss[size(jacobian, 1)];
    input Real mass[:], factor[size(mass, 1)], inverseDiagonal[size(jacobian, 2)];
    input Integer columns[size(mass, 1)], rowEnd[size(jacobian, 2)];
    input Real smoothAcceleration[size(jacobian, 2)], previousAcceleration[size(jacobian, 2)];
    input Real tolerance;
    input Integer activeRows, equalities, frictionRows, iterationLimit;
    input Boolean warmStart = true;
    input Boolean momentum = true;
    input Integer sweepCapacity = 100;
    output Real initialForce[size(jacobian, 1)], force[size(jacobian, 1)];
    output Integer state[size(jacobian, 1)], iterations;
    output Real generalizedForce[size(jacobian, 2)], acceleration[size(jacobian, 2)], improvement;
  protected
    Real trace;
  algorithm
    trace := 0;
    for axis in 1:size(jacobian, 2) loop
      trace := trace + mass[rowEnd[axis]];
    end for;
    initialForce := warmStartScalar(metric, jacobian, reference, smoothResidual, inverseRegularization,
      regularization, previousAcceleration, frictionLoss, equalities, frictionRows, activeRows, warmStart);
    (force, state, iterations, improvement) := solveScalar(metric, smoothResidual,
      initialForce, frictionLoss, 1/max(1e-15, trace), tolerance, iterationLimit, equalities, frictionRows,
      activeRows, momentum, sweepCapacity);
    generalizedForce := BLAS.transposeMultiply(jacobian, force, activeRows);
    acceleration := if activeRows == 0 then smoothAcceleration
      else BLAS.solveLD(factor, columns, rowEnd, inverseDiagonal, generalizedForce) + smoothAcceleration;
  end solvePrepared;

  function solveScalar "Solve a dense dual problem with scalar constraint rows"
    input Real metric[:, size(metric, 1)] "Projected inertia plus regularization";
    input Real residual[size(metric, 1)] "Smooth constraint residual";
    input Real initialForce[size(metric, 1)] "Warm force after dual cost selection";
    input Real frictionLoss[size(metric, 1)] "Bounds on dry-friction rows";
    input Real inertiaScale "Reciprocal of the clamped inertia trace";
    input Real tolerance;
    input Integer iterationLimit;
    input Integer equalities = 0;
    input Integer frictionRows = 0;
    input Integer activeRows = size(metric, 1);
    input Boolean momentum = true;
    input Integer sweepCapacity = 100 "Structural bound for the run-time iteration limit";
    output Real force[size(metric, 1)];
    output Integer state[size(metric, 1)] "Native dual constraint states";
    output Integer iterations;
    output Real improvement "Scaled decrease from the final sweep";
  protected
    Integer rows = size(metric, 1);
    Real diagonalInverse[rows];
    Integer order[rows];
    Integer randomState[4] = {1, 0, 0, 0} "State after the reference seed advance";
    Integer momentumStep = 0;
    Real previous[rows], extrapolated[rows];
    Real beta, restartProduct;
  algorithm
    assert(equalities >= 0 and frictionRows >= 0 and activeRows >= equalities + frictionRows
      and activeRows <= rows, "Invalid PGS row prefix");
    assert(iterationLimit >= 0 and iterationLimit <= sweepCapacity, "PGS iteration limit exceeds the sweep capacity");
    force := zeros(rows);
    diagonalInverse := zeros(rows);
    order := 1:rows;
    for row in 1:rows loop
      if row > activeRows then
        break;
      end if;
      force[row] := initialForce[row];
      diagonalInverse[row] := 1/metric[row, row];
    end for;
    previous := force;
    iterations := 0;
    improvement := 0;
    if activeRows > 0 then
      for iteration in 1:sweepCapacity loop
        if iteration > iterationLimit then
          break;
        end if;
        if momentum then
          beta := if iteration == 1 then 0 else (momentumStep - 1)/(momentumStep + 2);
          extrapolated := force;
          if beta > 0 then
            for row in 1:rows loop
              if row > activeRows then
                break;
              end if;
              extrapolated[row] := project(force[row] + beta*(force[row] - previous[row]),
                row, equalities, frictionRows, frictionLoss[row]);
            end for;
          end if;
          previous := force;
          force := extrapolated;
        end if;
        (order, randomState) := shuffle(order, activeRows, randomState);
        (force, improvement) := sweepScalar(metric, residual, diagonalInverse,
          force, order, equalities, frictionRows, frictionLoss, activeRows);
        improvement := improvement*inertiaScale;
        if momentum then
          restartProduct := 0;
          if iteration > 1 then
            for row in 1:rows loop
              if row > activeRows then
                break;
              end if;
              restartProduct := restartProduct +
                (force[row] - extrapolated[row])*(extrapolated[row] - previous[row]);
            end for;
          end if;
          momentumStep := if restartProduct < 0 then 0 else momentumStep + 1;
        end if;
        iterations := iteration;
        if improvement < tolerance then
          break;
        end if;
      end for;
    end if;
    state := classifyScalar(force, frictionLoss, equalities, frictionRows, activeRows);
  end solveScalar;

  function warmStartScalar "Accept the primal warm force when its dual cost is nonpositive"
    input Real metric[:, size(metric, 1)];
    input Real jacobian[size(metric, 1), :];
    input Real reference[size(metric, 1)];
    input Real residual[size(metric, 1)] "Smooth constraint residual";
    input Real inverseRegularization[size(metric, 1)];
    input Real regularization[size(metric, 1)];
    input Real previousAcceleration[size(jacobian, 2)];
    input Real frictionLoss[size(metric, 1)];
    input Integer equalities, frictionRows, activeRows;
    input Boolean enabled;
    output Real force[size(metric, 1)];
  protected
    Real previousResidual[size(metric, 1)], product[size(metric, 1)];
    Real cost;
  algorithm
    force := zeros(size(metric, 1));
    if enabled and activeRows > 0 then
      previousResidual := BLAS.residual(jacobian, previousAcceleration, reference, activeRows);
      (force,,) := Primal.constraints(previousResidual, inverseRegularization, regularization,
        frictionLoss, equalities, frictionRows, activeRows = activeRows);
      product := zeros(size(metric, 1));
      for row in 1:size(metric, 1) loop
        if row > activeRows then
          break;
        end if;
        product[row] := BLAS.dot(metric[row, :], force, activeRows);
      end for;
      cost := BLAS.dot(force, residual, activeRows) + 0.5*BLAS.dot(force, product, activeRows);
      if cost > 0 then
        force := zeros(size(metric, 1));
      end if;
    end if;
  end warmStartScalar;

protected
  constant Integer radix = 65536 "One unsigned 16-bit limb";
  constant Integer multiplier[4] = {32557, 19605, 62509, 22609} "Little-endian PCG multiplier";
  constant Integer powersOfTwo[33] = {
    1, 2, 4, 8, 16, 32, 64, 128, 256, 512, 1024, 2048, 4096, 8192, 16384, 32768,
    65536, 131072, 262144, 524288, 1048576, 2097152, 4194304, 8388608, 16777216,
    33554432, 67108864, 134217728, 268435456, 536870912, 1073741824, 2147483648,
    4294967296};

  function randomWord "Return the PCG32 word and advance the four unsigned limbs"
    input Integer state[4];
    output Integer word;
    output Integer nextState[4];
  protected
    Integer carry, low, high, rotation, shifted, mask, toggled;
  algorithm
    carry := 1;
    for limb in 1:4 loop
      for factor in 1:limb loop
        carry := carry + state[factor]*multiplier[limb + 1 - factor];
      end for;
      nextState[limb] := mod(carry, radix);
      carry := div(carry, radix);
    end for;

    low := state[1] + radix*state[2];
    high := state[3] + radix*state[4];
    rotation := div(high, 134217728);
    // The low 32 bits of ((state >> 18) XOR state) >> 27
    // are (state >> 45) XOR the low 32 bits of (state >> 27).
    shifted := div(low, 134217728) + 32*mod(high, 134217728);
    mask := div(high, 8192);
    for bit in 1:19 loop
      if mod(mask, 2) <> 0 then
        toggled := mod(div(shifted, powersOfTwo[bit]), 2);
        shifted := shifted + (1 - 2*toggled)*powersOfTwo[bit];
      end if;
      mask := div(mask, 2);
    end for;
    word := div(shifted, powersOfTwo[rotation + 1])
      + mod(shifted, powersOfTwo[rotation + 1])*powersOfTwo[33 - rotation];
  end randomWord;

  function shuffle "Shuffle the previous visitation order over the populated prefix"
    input Integer order[:];
    input Integer activeRows;
    input Integer randomState[4];
    output Integer shuffled[size(order, 1)];
    output Integer nextState[4];
  protected
    Integer row, draw, selected, value;
  algorithm
    shuffled := order;
    nextState := randomState;
    for offset in 1:size(order, 1) - 1 loop
      row := activeRows + 1 - offset;
      if row < 2 then
        break;
      end if;
      (draw, nextState) := randomWord(nextState);
      selected := mod(draw, row) + 1;
      value := shuffled[row];
      shuffled[row] := shuffled[selected];
      shuffled[selected] := value;
    end for;
  end shuffle;

  function project "Project a scalar force onto its native constraint domain"
    input Real force;
    input Integer row, equalities, frictionRows;
    input Real frictionLoss;
    output Real projected;
  algorithm
    if row > equalities + frictionRows then
      projected := if force < 0 then 0 else force;
    elseif row > equalities then
      projected := if force < -frictionLoss then -frictionLoss
        else if force > frictionLoss then frictionLoss else force;
    else
      projected := force;
    end if;
  end project;

  function sweepScalar "Visit each selected scalar constraint and accept its cost decrease"
    input Real metric[:, size(metric, 1)];
    input Real residual[size(metric, 1)], diagonalInverse[size(metric, 1)];
    input Real initialForce[size(metric, 1)];
    input Integer order[size(metric, 1)], equalities, frictionRows;
    input Real frictionLoss[size(metric, 1)];
    input Integer activeRows;
    output Real force[size(metric, 1)];
    output Real improvement;
  protected
    Integer row;
    Real value, trial, delta, change;
  algorithm
    force := initialForce;
    improvement := 0;
    for visit in 1:size(order, 1) loop
      if visit > activeRows then
        break;
      end if;
      row := order[visit];
      value := residual[row] + BLAS.dot(metric[row, :], force, activeRows);
      trial := project(force[row] - value*diagonalInverse[row], row, equalities, frictionRows, frictionLoss[row]);
      delta := trial - force[row];
      change := 0.5*delta*delta*(1/diagonalInverse[row]) + delta*value;
      if not (change > 1e-10) then
        force[row] := trial;
        improvement := improvement - change;
      end if;
    end for;
  end sweepScalar;

  function classifyScalar "Classify the final dual force for each scalar row"
    input Real force[:], frictionLoss[size(force, 1)];
    input Integer equalities, frictionRows, activeRows;
    output Integer state[size(force, 1)];
  algorithm
    state := fill(Primal.Satisfied, size(force, 1));
    for row in 1:size(force, 1) loop
      if row > activeRows then
        break;
      end if;
      if row <= equalities then
        state[row] := Primal.Quadratic;
      elseif row <= equalities + frictionRows then
        state[row] := if force[row] <= -frictionLoss[row] then Primal.LinearPositive
          else if force[row] >= frictionLoss[row] then Primal.LinearNegative else Primal.Quadratic;
      elseif force[row] > 0 then
        state[row] := Primal.Quadratic;
      end if;
    end for;
  end classifyScalar;

  annotation(Documentation(info = "<html>
<p>Replays the dense, monolithic scalar-row path of
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_solver.c\">MuJoCo 4.1.0 PGS</a>
with binary64 arithmetic. Supply leading equality rows, then friction-loss
rows, then unilateral rows. The iteration order follows the native seeded
shuffle. Momentum follows the native scalar projection and restart rule.</p>
<p>Use <code>projectMetric</code> to form the metric from the inertia
factor and the Jacobian. <code>solvePrepared</code> selects the initial
force from the carried acceleration, runs the sweeps, and computes
the final generalized force and joint acceleration.</p>
</html>"));
end PGS;
