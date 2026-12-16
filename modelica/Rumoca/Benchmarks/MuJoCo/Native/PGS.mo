// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package PGS "Native projected Gauss–Seidel constraint solver"
  import Rumoca.Benchmarks.MuJoCo.ConstraintState;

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
    input Integer coneDimensions[:] = fill(0, 0) "Cone width at its first row, zero at scalar and continuation rows";
    input Real coneFriction[size(coneDimensions, 1), 5] = zeros(size(coneDimensions, 1), 5);
    input Real coneMu[size(coneDimensions, 1)] = zeros(size(coneDimensions, 1));
    output Real initialForce[size(jacobian, 1)], force[size(jacobian, 1)];
    output Integer state[size(jacobian, 1)], iterations;
    output Real generalizedForce[size(jacobian, 2)], acceleration[size(jacobian, 2)], improvement;
  protected
    Real trace;
    Integer starts[size(metric, 1)], count;
  algorithm
    trace := 0;
    for axis in 1:size(jacobian, 2) loop
      trace := trace + mass[rowEnd[axis]];
    end for;
    if size(coneDimensions, 1) == 0 then
      initialForce := warmStartScalar(metric, jacobian, reference, smoothResidual, inverseRegularization,
        regularization, previousAcceleration, frictionLoss, equalities, frictionRows, activeRows, warmStart);
      (force, state, iterations, improvement) := solveScalar(metric, smoothResidual,
        initialForce, frictionLoss, 1/max(1e-15, trace), tolerance, iterationLimit, equalities, frictionRows,
        activeRows, momentum, sweepCapacity);
    else
      assert(size(coneDimensions, 1) == size(metric, 1), "The cone layout must cover the metric rows");
      (starts, count) := blockStarts(coneDimensions, equalities + frictionRows, activeRows);
      initialForce := warmStartCones(metric, jacobian, reference, smoothResidual, inverseRegularization,
        regularization, previousAcceleration, frictionLoss, equalities, frictionRows, activeRows, warmStart,
        starts, count, coneDimensions, coneFriction, coneMu);
      (force, state, iterations, improvement) := solveBlocks(metric, smoothResidual,
        initialForce, frictionLoss, 1/max(1e-15, trace), tolerance, iterationLimit, equalities, frictionRows,
        activeRows, momentum, sweepCapacity, starts, count, coneDimensions, coneFriction, coneMu);
    end if;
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
  algorithm
    (force, state, iterations, improvement) := solveBlocks(metric, residual, initialForce, frictionLoss,
      inertiaScale, tolerance, iterationLimit, equalities, frictionRows, activeRows, momentum, sweepCapacity,
      1:size(metric, 1), activeRows, fill(0, size(metric, 1)), zeros(size(metric, 1), 5), zeros(size(metric, 1)));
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
    Real previousResidual[size(metric, 1)];
  algorithm
    force := zeros(size(metric, 1));
    if enabled and activeRows > 0 then
      previousResidual := BLAS.residual(jacobian, previousAcceleration, reference, activeRows);
      (force,,) := Primal.constraints(previousResidual, inverseRegularization, regularization,
        frictionLoss, equalities, frictionRows, activeRows = activeRows);
      force := acceptWarmForce(metric, residual, force, activeRows);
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

  function solveBlocks "Solve a dense dual problem in native block order"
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
    input Integer starts[size(metric, 1)], blockCount;
    input Integer coneDimensions[size(metric, 1)];
    input Real coneFriction[size(metric, 1), 5], coneMu[size(metric, 1)];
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
    order := starts;
    for row in 1:rows loop
      if row > activeRows then
        break;
      end if;
      force[row] := initialForce[row];
      diagonalInverse[row] := 1/metric[row, row];
    end for;
    previous := force;
    extrapolated := force;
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
            extrapolated := projectMomentum(force, previous, beta, equalities, frictionRows, frictionLoss,
              activeRows, starts, blockCount, coneDimensions, coneFriction);
          end if;
          previous := force;
          force := extrapolated;
        end if;
        (order, randomState) := shuffle(order, blockCount, randomState);
        (force, improvement) := sweep(metric, residual, diagonalInverse,
          force, order, equalities, frictionRows, frictionLoss, activeRows, blockCount, coneDimensions, coneFriction);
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
    state := classify(force, frictionLoss, equalities, frictionRows, starts, blockCount, coneDimensions, coneFriction, coneMu);
  end solveBlocks;

  function blockStarts "Validate and pack the ordered scalar and cone block starts"
    input Integer dimensions[:], scalarPrefix, activeRows;
    output Integer starts[size(dimensions, 1)], count;
  protected
    Integer nextRow, width;
  algorithm
    assert(scalarPrefix >= 0 and activeRows >= scalarPrefix and activeRows <= size(dimensions, 1),
      "Invalid PGS block prefix");
    starts := fill(0, size(dimensions, 1));
    count := 0;
    nextRow := 1;
    for row in 1:size(dimensions, 1) loop
      if row > activeRows then
        break;
      end if;
      width := dimensions[row];
      if row < nextRow then
        assert(width == 0, "Overlapping PGS cone blocks");
      else
        assert(width == 0 or ((width == 3 or width == 4 or width == 6)
          and row > scalarPrefix and width <= activeRows - row + 1), "Invalid PGS cone block");
        count := count + 1;
        starts[count] := row;
        nextRow := row + max(1, width);
      end if;
    end for;
  end blockStarts;

  function warmStartCones "Build candidate warm forces in the checked contact layout"
    input Real metric[:, size(metric, 1)];
    input Real jacobian[size(metric, 1), :];
    input Real reference[size(metric, 1)], residual[size(metric, 1)];
    input Real inverseRegularization[size(metric, 1)], regularization[size(metric, 1)];
    input Real previousAcceleration[size(jacobian, 2)], frictionLoss[size(metric, 1)];
    input Integer equalities, frictionRows, activeRows;
    input Boolean enabled;
    input Integer starts[size(metric, 1)], count, dimensions[size(metric, 1)];
    input Real friction[size(metric, 1), 5], mu[size(metric, 1)];
    output Real force[size(metric, 1)];
  protected
    Real previousResidual[size(metric, 1)], coneResidual[6], weights[6], candidate[6], scalarForce[1];
    Integer row, width, index;
  algorithm
    force := zeros(size(metric, 1));
    if enabled and activeRows > 0 then
      previousResidual := BLAS.residual(jacobian, previousAcceleration, reference, activeRows);
      for blockIndex in 1:size(starts, 1) loop
        if blockIndex > count then
          break;
        end if;
        row := starts[blockIndex];
        width := dimensions[row];
        if width == 0 then
          (scalarForce,,) := Primal.constraints({previousResidual[row]}, {inverseRegularization[row]},
            {regularization[row]}, {frictionLoss[row]}, if row <= equalities then 1 else 0,
            if row > equalities and row <= equalities + frictionRows then 1 else 0, friction = {0.0});
          force[row] := scalarForce[1];
        else
          coneResidual := zeros(6);
          weights := zeros(6);
          for axis in 1:6 loop
            if axis > width then
              break;
            end if;
            index := row + axis - 1;
            coneResidual[axis] := previousResidual[index];
            weights[axis] := inverseRegularization[index];
          end for;
          candidate := PGSCone.warmForce(coneResidual, weights, friction[row, :], mu[row], width);
          for axis in 1:6 loop
            if axis > width then
              break;
            end if;
            force[row + axis - 1] := candidate[axis];
          end for;
        end if;
      end for;
      force := acceptWarmForce(metric, residual, force, activeRows);
    end if;
  end warmStartCones;

  function acceptWarmForce "Apply the native dual warm-start acceptance test"
    input Real metric[:, size(metric, 1)];
    input Real residual[size(metric, 1)], candidate[size(metric, 1)];
    input Integer activeRows;
    output Real force[size(metric, 1)];
  protected
    Real product[size(metric, 1)];
    Real cost;
  algorithm
    product := zeros(size(metric, 1));
    for row in 1:size(metric, 1) loop
      if row > activeRows then
        break;
      end if;
      product[row] := BLAS.dot(metric[row, :], candidate, activeRows);
    end for;
    cost := BLAS.dot(candidate, residual, activeRows) + 0.5*BLAS.dot(candidate, product, activeRows);
    force := if cost > 0 then zeros(size(metric, 1)) else candidate;
  end acceptWarmForce;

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

  function projectMomentum "Extrapolate and project the force block by block"
    input Real force[:], previous[size(force, 1)], beta;
    input Integer equalities, frictionRows;
    input Real frictionLoss[size(force, 1)];
    input Integer activeRows, starts[size(force, 1)], blockCount, dimensions[size(force, 1)];
    input Real friction[size(force, 1), 5];
    output Real projected[size(force, 1)];
  protected
    Real candidate[6];
    Integer row, width;
  algorithm
    projected := force;
    for k in 1:size(force, 1) loop
      if k > activeRows then
        break;
      end if;
      projected[k] := force[k] + beta*(force[k] - previous[k]);
    end for;
    for blockIndex in 1:size(starts, 1) loop
      if blockIndex > blockCount then
        break;
      end if;
      row := starts[blockIndex];
      width := dimensions[row];
      if width == 0 then
        projected[row] := project(projected[row], row, equalities, frictionRows, frictionLoss[row]);
      else
        candidate := PGSCone.project(readBlock(projected, row, width), friction[row, :], width);
        for axis in 1:6 loop
          if axis > width then
            break;
          end if;
          projected[row + axis - 1] := candidate[axis];
        end for;
      end if;
    end for;
  end projectMomentum;

  function readBlock "Copy the active part of an elliptic block into a fixed-width buffer"
    input Real values[:];
    input Integer first, width;
    output Real entries[6];
  algorithm
    entries := zeros(6);
    for axis in 1:6 loop
      if axis > width then
        break;
      end if;
      entries[axis] := values[first + axis - 1];
    end for;
  end readBlock;

  function sweep "Visit each selected scalar or elliptic block and accept its cost decrease"
    input Real metric[:, size(metric, 1)];
    input Real residual[size(metric, 1)], diagonalInverse[size(metric, 1)];
    input Real initialForce[size(metric, 1)];
    input Integer order[size(metric, 1)], equalities, frictionRows;
    input Real frictionLoss[size(metric, 1)];
    input Integer activeRows, blockCount, dimensions[size(metric, 1)];
    input Real friction[size(metric, 1), 5];
    output Real force[size(metric, 1)];
    output Real improvement;
  protected
    Integer row, width;
    Real value, trial, delta, change, candidate[6];
  algorithm
    force := initialForce;
    improvement := 0;
    for visit in 1:size(order, 1) loop
      if visit > blockCount then
        break;
      end if;
      row := order[visit];
      width := dimensions[row];
      if width == 0 then
        value := residual[row] + BLAS.dot(metric[row, :], force, activeRows);
        trial := project(force[row] - value*diagonalInverse[row], row, equalities, frictionRows, frictionLoss[row]);
        delta := trial - force[row];
        change := 0.5*delta*delta*(1/diagonalInverse[row]) + delta*value;
        if not (change > 1e-10) then
          force[row] := trial;
          improvement := improvement - change;
        end if;
      else
        (candidate, change) := coneStep(metric, residual, force, activeRows, row, width,
          diagonalInverse[row], friction[row, :]);
        for axis in 1:6 loop
          if axis > width then
            break;
          end if;
          force[row + axis - 1] := candidate[axis];
        end for;
        improvement := improvement + change;
      end if;
    end for;
  end sweep;

  function coneStep "Gather the dense local metric and residual for a cone visit"
    input Real metric[:, size(metric, 1)], residual[size(metric, 1)], force[size(metric, 1)];
    input Integer activeRows, first, width;
    input Real diagonalInverse, friction[5];
    output Real updated[6], improvement;
  protected
    Real blockMetric[6, 6], localResidual[6];
    Integer row;
  algorithm
    blockMetric := zeros(6, 6);
    localResidual := zeros(6);
    for axis in 1:6 loop
      if axis > width then
        break;
      end if;
      row := first + axis - 1;
      localResidual[axis] := residual[row] + BLAS.dot(metric[row, :], force, activeRows);
      for column in 1:6 loop
        if column > width then
          break;
        end if;
        blockMetric[axis, column] := metric[row, first + column - 1];
      end for;
    end for;
    (updated, improvement) := PGSCone.update(blockMetric, localResidual, readBlock(force, first, width),
      diagonalInverse, friction, width);
  end coneStep;

  function classify "Classify the final dual forces over the populated blocks"
    input Real force[:], frictionLoss[size(force, 1)];
    input Integer equalities, frictionRows, starts[size(force, 1)], blockCount, dimensions[size(force, 1)];
    input Real friction[size(force, 1), 5], mu[size(force, 1)];
    output Integer state[size(force, 1)];
  protected
    Integer row, width, region;
  algorithm
    state := fill(ConstraintState.Satisfied, size(force, 1));
    for blockIndex in 1:size(starts, 1) loop
      if blockIndex > blockCount then
        break;
      end if;
      row := starts[blockIndex];
      width := dimensions[row];
      if width > 0 then
        region := PGSCone.classify(readBlock(force, row, width), friction[row, :], mu[row], width);
        for axis in 1:6 loop
          if axis > width then
            break;
          end if;
          state[row + axis - 1] := region;
        end for;
      elseif row <= equalities then
        state[row] := ConstraintState.Quadratic;
      elseif row <= equalities + frictionRows then
        state[row] := if force[row] <= -frictionLoss[row] then ConstraintState.LinearPositive
          else if force[row] >= frictionLoss[row] then ConstraintState.LinearNegative else ConstraintState.Quadratic;
      elseif force[row] > 0 then
        state[row] := ConstraintState.Quadratic;
      end if;
    end for;
  end classify;

  annotation(Documentation(info = "<html>
<p>Replays the dense, monolithic constraint path of
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_solver.c\">MuJoCo 4.1.0 PGS</a>
with binary64 arithmetic. Supply leading equality rows, then friction-loss
rows, then unilateral rows or elliptic blocks. For a mixed problem,
give dimensions and cone coefficients at the first row of each elliptic
block. The seeded shuffle visits whole blocks. Momentum applies the
projection and restart rule in the reference arithmetic order.</p>
<p>Use <code>projectMetric</code> to form the metric from the inertia
factor and the Jacobian. <code>solvePrepared</code> selects the initial
force from the carried acceleration, runs the sweeps, and computes
the final generalized force and joint acceleration.</p>
</html>"));
end PGS;
