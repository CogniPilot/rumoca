// SPDX-License-Identifier: Apache-2.0
// Flat walking solver and line search adapted from MuJoCo Warp 4.1.0 solver.py.
// Copyright 2025 The Newton Developers
// Copyright 2026 CogniPilot Foundation.
model MicroDuckWalkingNewton "Dense Newton solve and damped integration for flat walking"
  import Arithmetic = Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;
  import Stages = Rumoca.Benchmarks.MuJoCo.Warp.NewtonStages;
  import Parallel = Rumoca.Benchmarks.MuJoCo.Warp.ParallelLine;
  import Line = Rumoca.Benchmarks.MuJoCo.Warp.NewtonLine;
  import Hessian = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckWalkingHessian;
  import Integration = Rumoca.Benchmarks.MuJoCo.Warp.Integration;
  import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  constant Integer rowCapacity = 64 "Legacy floor-only replay";

  // Warp's dense walking specialization rounds the reciprocal before the FMA.
  package WalkingNewton
    import Cuda = Rumoca.Benchmarks.MuJoCo.Warp.Cuda;
    function bracket
      input Real base, numerator, denominator;
      output Real difference;
    algorithm
      difference := Rumoca.MathUtilities.fusedMultiplyAdd(-numerator,Cuda.divide(1,denominator),base);
    end bracket;
    package Search
      extends Rumoca.Benchmarks.MuJoCo.Warp.LineSearch(
        redeclare function divide = Cuda.divide,
        redeclare function squareRoot = Cuda.squareRoot,
        redeclare function subtractQuotient = WalkingNewton.bracket);
    end Search;
  end WalkingNewton;

  function activeRows
    input Real rows[:,28];
    output Integer count;
  algorithm
    count := 0;
    for i in 1:size(rows,1) loop
      if rows[i,27] <= 0 then
        break;
      end if;
      count := count + 1;
    end for;
    assert(count >= 15, "Expected a leading dry-friction row for each motor");
  end activeRows;

  function scaleInertia
    input Real smooth[219];
    output Real scale;
  algorithm
    scale := Arithmetic.inertiaScale(smooth[1:156],Layout.diagonal);
  end scaleInertia;

  function momentum
    input Real smooth[219], vector[21];
    input Integer axis;
    output Real value;
  protected
    Integer point, pastLast;
  algorithm
    // Read the original one-based tables directly in massProductRow order.
    // Packing the complete gather into arguments here builds it in every lane.
    value := 0;
    point := Layout.rowStart[axis];
    pastLast := Layout.rowStart[axis+1];
    while point < pastLast loop
      value := fusedMultiplyAdd(smooth[Layout.massEntry[point]],vector[Layout.columns[point]],value);
      point := point + 1;
    end while;
  end momentum;

  function projectRow
    input Real row[28], vector[21];
    input Boolean subtractReference;
    output Real value;
  algorithm
    value := 0;
    for i in 1:21 loop
      value := fusedMultiplyAdd(row[i],vector[i],value);
    end for;
    if subtractReference then
      value := value - row[26];
    end if;
  end projectRow;

  function transposeRow
    input Real rows[:,28], force[size(rows,1)];
    input Integer count, axis;
    output Real value;
  algorithm
    value := 0;
    for row in 1:size(rows,1) loop
      if row > count then
        break;
      end if;
      value := fusedMultiplyAdd(rows[row,axis],force[row],value);
    end for;
  end transposeRow;

  function applyDamping
    input Real inertiaAndRate[2], stepSize;
    output Real value;
  algorithm
    value := Integration.dampedDiagonal(inertiaAndRate[1],stepSize,inertiaAndRate[2]);
  end applyDamping;

  function searchTerms
    input Real solution, gradient;
    output Real values[3];
  algorithm
    values := {-solution,solution*solution,gradient*solution};
  end searchTerms;

  function integrateState
    input Real position[22], velocity[21], acceleration[21], stepSize;
    output Real next[43];
  algorithm
    next[23:43] := Integration.advanceVelocity(velocity,acceleration,stepSize);
    next[1:22] := Integration.advancePosition(position,next[23:43],Layout.jointType,
      Layout.positionStart,Layout.velocityStart,stepSize);
  end integrateState;

  input Real smooth[219] = zeros(219), velocity[21] = zeros(21), stepSize = 0.005;
  input Real configuration[22] = zeros(22), rows[rowCapacity,28] = ones(rowCapacity,28);
  input Real warm[21] = zeros(21), states[rowCapacity] = zeros(rowCapacity), prior[rowCapacity] = zeros(rowCapacity);
  input Real denseRow[28] = zeros(28), entry = 0, factor = 1, previousValue = 0;
  input Integer rowIndex = 1, columnIndex = 1, count = 15, oldState = 0, iteration = 0, limit = 10;
  input Boolean changed = true, active = true, frictionRow = true, equalityRow = false;
  input Real norm = 0, improvement = 0, gradient = 0, weight = 1, residual = 0, loss = 0;
  input Real massAcceleration = 0, smoothForce = 0, direction = 0, massDirection = 0;
  input Real sums[2] = zeros(2), gauss[2] = zeros(2), point[3] = zeros(3);
  input Real left[4] = zeros(4), right[4] = zeros(4), trial[3] = zeros(3), points[3,3] = zeros(3,3);
  input Real costAtZero = 0, scale = 1, decrement = 0, searchSquared = 0, inertiaScale = 1;
  input Real tolerance = 1e-6, lineTolerance = 0.01, alpha = 0;
  output Integer activeCount, newState, nextIteration;
  output Boolean quadraticChanged, stateChanged, finished, overflow;
  output Real diagonal, damped, inverse[1], scaled, eliminated, pivots[2], terms[3];
  output Real inertiaReciprocal, seed, ma, projectionValue, rowForce, transposeValue;
  output Real h, adjusted, grad, gradSquare, nextScale, nextNorm, nextDecrement, recovered, integrated[43];
  output Real linear[2], equality[2], rowPoint[4], quadratic[3], decision[7], trialAlpha[3], updated[11];
  input Real parallelTrials[20,2] = zeros(20,2), parallelRay[1,2] = zeros(1,2);
  output Real polynomial[3], candidate[2], parallelAlpha, objective, nextValue;
  output Boolean parallelDone;
  output Real rowTrials[3,3], tileSum, advanced;
protected
  Clock tick = Clock(1,200);
equation
  when tick then
    polynomial = Parallel.smooth(sample(warm),sample(velocity),sample(warm),sample(velocity),
      sample(warm),sample(velocity));
    candidate = Parallel.trial(sample(point),sample(rows),sample(prior),sample(states),
      sample(count),15,sample(rowIndex),20,1e-6);
    parallelAlpha = Parallel.best(sample(parallelTrials));
    objective = Parallel.objective(sample(point),sample(rows),sample(prior),sample(count),15);
    nextValue = Parallel.advance(sample(parallelRay),sample(entry));
    parallelDone = Parallel.converged(sample(costAtZero),sample(improvement),sample(norm),
      sample(inertiaScale),sample(tolerance),21);
    activeCount = activeRows(sample(rows));
    inertiaReciprocal = scaleInertia(sample(smooth));
    diagonal = Hessian.inertiaEntry(sample(smooth),sample(rowIndex),sample(columnIndex));
    damped = applyDamping({sample(entry),sample(factor)},sample(stepSize));
    seed = Arithmetic.initialAccelerationElement(sample(entry),sample(previousValue),sample(count),sample(active),sample(changed));
    ma = momentum(sample(smooth),sample(warm),sample(rowIndex));
    projectionValue = projectRow(sample(denseRow),sample(warm),sample(active));
    (rowForce,newState,quadraticChanged,stateChanged) = Arithmetic.trackedConstraint(
      sample(residual),sample(weight),sample(loss),sample(equalityRow),sample(frictionRow),sample(oldState));
    transposeValue = transposeRow(sample(rows),sample(prior),sample(count),sample(columnIndex));
    h = Hessian.cell(sample(smooth),sample(rows),sample(states),sample(count),sample(rowIndex),sample(columnIndex));
    adjusted = Arithmetic.hessianDelta(sample(entry),sample(factor),sample(previousValue),
      sample(weight),newState);
    (grad,gradSquare) = Stages.gradientAndSquare(sample(smoothForce),sample(entry),sample(massAcceleration));
    (nextScale,nextNorm,nextDecrement) = Stages.update(sample(scale),sample(norm),sample(decrement),
      sample(alpha),sample(changed));
    pivots = Stages.factorPivot(sample(entry));
    inverse = Stages.inverseDiagonal(sample(entry));
    scaled = Stages.scaleEntry({sample(entry),sample(factor)});
    eliminated = Stages.eliminateEntry({sample(entry),sample(factor),sample(previousValue)});
    terms = searchTerms(sample(entry),sample(gradient));
    linear = Line.smoothQuadratic(sample(massAcceleration),sample(smoothForce),sample(direction),sample(massDirection),sample(sums));
    equality = Line.equalityQuadratic(sample(residual),sample(direction),sample(weight),sample(sums));
    rowPoint = WalkingNewton.Search.pyramidalPoint(sample(residual),sample(direction),sample(weight),sample(loss),
      sample(alpha),sample(frictionRow),sample(active));
    rowTrials = WalkingNewton.Search.pyramidalTrials(sample(residual),sample(direction),sample(weight),sample(loss),
      sample(trial),sample(frictionRow));
    quadratic = Line.smoothPoint(sample(gauss),sample(alpha));
    decision = Line.firstTrial(sample(gauss),sample(point),sample(costAtZero),sample(scale),sample(decrement),
      sample(searchSquared),sample(inertiaScale),sample(tolerance),sample(lineTolerance));
    trialAlpha = WalkingNewton.Search.nextTrials(sample(left),sample(right));
    updated = WalkingNewton.Search.advanceBracket(sample(left),sample(right),sample(trial),sample(points),
      sample(tolerance),sample(alpha),sample(improvement));
    advanced = sum(Line.advanceValue(sample(alpha),sample(direction),sample(residual)));
    tileSum = Line.addTileComponent(sample(alpha),sample(improvement));
    (nextIteration,finished,overflow) = Stages.stopping(sample(inertiaScale),sample(norm),sample(decrement),
      sample(improvement),sample(alpha),sample(tolerance),sample(iteration),sample(limit));
    recovered = Stages.recover(sample(massAcceleration),sample(smoothForce),sample(gradient),sample(scale),sample(active));
    integrated = integrateState(sample(configuration),sample(velocity),sample(warm),sample(stepSize));
  end when;
end MicroDuckWalkingNewton;

model PollenWalkingNewton "Self-contact and both soles on the flat training task"
  // 15 friction rows, at most one active limit per hinge, and six pairs
  // with at most four points and four pyramid edges per point.
  extends MicroDuckWalkingNewton(rowCapacity=128);
end PollenWalkingNewton;
