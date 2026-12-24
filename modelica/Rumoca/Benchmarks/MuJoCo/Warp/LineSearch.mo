// SPDX-License-Identifier: Apache-2.0
// Derived from MuJoCo Warp 4.1.0, Copyright 2025 The Newton Developers.
within Rumoca.Benchmarks.MuJoCo.Warp;
partial package LineSearch "One-warp constraint line search"
  import Rumoca.MathUtilities.fusedMultiplyAdd;
  import Rumoca.Benchmarks.MuJoCo.ConstraintState;
  import Rumoca.Benchmarks.MuJoCo.Warp.Reduction;

  replaceable partial function divide "Division for the selected arithmetic"
    input Real numerator;
    input Real denominator;
    output Real quotient;
  end divide;

  replaceable partial function squareRoot "Square root for the selected arithmetic"
    input Real radicand;
    output Real root;
  end squareRoot;

  replaceable partial function subtractQuotient "Subtract a quotient using the selected arithmetic"
    input Real base;
    input Real numerator;
    input Real denominator;
    output Real difference;
  end subtractQuotient;

  partial function searchInterface "Inputs and result of the line search"
    input Real massAcceleration[:];
    input Real smoothForce[size(massAcceleration, 1)];
    input Real direction[size(massAcceleration, 1)];
    input Real massDirection[size(massAcceleration, 1)];
    input Real residual[:];
    input Real rowDirection[size(residual, 1)];
    input Real inverseRegularization[size(residual, 1)];
    input Integer activeRows;
    input Real gradScale;
    input Real decrement;
    input Real directionSquared;
    input Real inertiaScale;
    input Real tolerance;
    input Real lineTolerance;
    input Integer iterations;
    input Boolean useNewton = true "Use the Newton ray's known slope and curvature";
    output Real alpha;
    output Real improvement;
    output Boolean exhausted "The accepted step is below the arithmetic noise floor";
  end searchInterface;

  partial function contactSearchInterface "Inputs and result of a line search with contact layout"
    extends searchInterface;
    input Integer coneWidth[:] = fill(0, 0) "Width at each cone's normal row, zero at other rows";
    input Real coneFriction[size(coneWidth, 1), 5] = zeros(size(coneWidth, 1), 5);
    input Real muScale = 1 "Reciprocal square root of the impedance ratio";
    input Integer equalities = 0 "Number of leading equality rows";
    input Integer frictionRows = 0 "Number of dry-friction rows after the equalities";
    input Real frictionLoss[size(residual, 1)] = zeros(size(residual, 1));
  end contactSearchInterface;

  function search "Choose a step from the shifted constraint objective"
    extends contactSearchInterface;
  protected
    Integer rows = size(residual, 1);
    Real coneQuad[rows, 3, 3], coneMu[rows], coneOrigin[rows, 3];
    Integer coneRegion[rows];
    Real frictionBound[rows];
    Real gauss[2];
    Real firstAlpha;
    Real trial[1, 4];
    Real initialRows[4];
    Real atZero[3];
    Real left[3];
    Real right[3];
    Real leftAlpha;
    Real rightAlpha;
    Real interval[3];
    Real candidates[3, 3];
    Real point[3];
    Real noise;
    Real acceptTolerance;
    Real floor;
    Real rowCurvature;
    Real rowCost;
    Real magnitude;
    Integer accepted;
    Boolean changed;
  algorithm
    assert(equalities >= 0 and frictionRows >= 0 and equalities + frictionRows <= activeRows
      and activeRows <= rows, "Invalid active constraint row prefix");
    gauss := gaussTerms(massAcceleration, smoothForce, direction, massDirection, residual, rowDirection,
      inverseRegularization, equalities);
    frictionBound := {if row > equalities and row <= equalities + frictionRows then
      safeDivide(frictionLoss[row], inverseRegularization[row]) else 0 for row in 1:rows};
    if size(coneWidth, 1) == 0 then
      coneQuad := zeros(rows, 3, 3);
      coneMu := zeros(rows);
      coneOrigin := zeros(rows, 3);
      coneRegion := fill(unilateral, rows);
    else
      assert(size(coneWidth, 1) == rows, "The cone layout must cover the constraint rows");
      (coneQuad, coneMu, coneOrigin, coneRegion) :=
        prepareCones(residual, rowDirection, inverseRegularization, activeRows, coneWidth, coneFriction, muScale,
          equalities + frictionRows);
    end if;
    if useNewton then
      firstAlpha := gradScale;
      trial := evaluate({firstAlpha}, gauss, residual, rowDirection, inverseRegularization, activeRows, Trial.SolverFirst,
        coneQuad, coneMu, coneOrigin, coneRegion, equalities, frictionRows, frictionLoss, frictionBound);
      atZero := {0, -safeDivide(decrement, gradScale), safeDivide(decrement, gradScale*gradScale)};
      rowCurvature := fusedMultiplyAdd(-2, gauss[2], atZero[curvature]);
      rowCost := trial[1, 4];
    else
      initialRows := rowTerms(residual, rowDirection, inverseRegularization, activeRows, 0, Trial.SolverFirst, true,
        coneQuad, coneMu, coneOrigin, coneRegion, equalities, frictionRows, frictionLoss, frictionBound);
      trial := zeros(1, 4);
      rowCost := initialRows[cost];
      rowCurvature := initialRows[curvature];
      atZero := {0, gauss[1] + initialRows[slope], 2*gauss[2] + rowCurvature};
      firstAlpha := -safeDivide(atZero[slope], atZero[curvature]);
    end if;
    magnitude := squareRoot(2*max(rowCost, 0)*max(rowCurvature, 0)) + abs(gauss[1]);
    noise := noiseEpsilon*magnitude;
    acceptTolerance := max(divide((tolerance*lineTolerance)*squareRoot(directionSquared), inertiaScale), noise);
    floor := if useNewton and size(coneWidth, 1) == 0 then
      noiseEpsilon*max(1, safeDivide(magnitude, atZero[curvature])) else 0;
    alpha := 0;
    improvement := 0;
    if abs(atZero[slope]) >= noise then
      if not useNewton then
        trial := evaluate({firstAlpha}, gauss, residual, rowDirection, inverseRegularization, activeRows, Trial.SolverFirst,
          coneQuad, coneMu, coneOrigin, coneRegion, equalities, frictionRows, frictionLoss, frictionBound);
      end if;
      point := {trial[1, cost], trial[1, slope], trial[1, curvature]};
      if accepts(point[cost], point[slope], acceptTolerance) then
        alpha := firstAlpha;
        improvement := -point[cost];
      else
        if point[slope] < atZero[slope] then
          left := point;
          leftAlpha := firstAlpha;
          right := atZero;
          rightAlpha := 0;
        else
          left := atZero;
          leftAlpha := 0;
          right := point;
          rightAlpha := firstAlpha;
        end if;
        for iteration in 1:iterations loop
          interval := {subtractQuotient(leftAlpha, left[slope], nonzero(left[curvature])),
            subtractQuotient(rightAlpha, right[slope], nonzero(right[curvature])),
            0.5*(leftAlpha + rightAlpha)};
          candidates := evaluateBracket(interval, gauss, residual, rowDirection, inverseRegularization, activeRows,
            coneQuad, coneMu, coneOrigin, coneRegion, equalities, frictionRows, frictionLoss, frictionBound);
          accepted := bestCandidate(candidates, acceptTolerance);
          if accepted > 0 then
            alpha := interval[accepted];
            improvement := -candidates[accepted, cost];
            break;
          end if;
          (left, leftAlpha, right, rightAlpha, changed) :=
            refineBracket(left, leftAlpha, right, rightAlpha, interval, candidates);
          if left[cost] < 0 or right[cost] < 0 then
            alpha := if left[cost] < right[cost] then leftAlpha else rightAlpha;
            improvement := -min(left[cost], right[cost]);
          end if;
          if not changed then
            break;
          end if;
        end for;
      end if;
    end if;
    exhausted := abs(alpha) < floor;
  end search;

  function pyramidalPoint "Evaluate one non-equality row at a trial point"
    input Real residual, direction, weight, frictionLoss, alpha;
    input Boolean friction, bracket;
    output Real value[4];
  protected
    Real bound, point[3], origin[3];
  algorithm
    if friction then
      bound := safeDivide(frictionLoss, weight);
      point := FrictionLine.shifted(residual, direction, frictionLoss, bound, weight, alpha);
      origin := FrictionLine.origin(residual, direction, frictionLoss, bound, weight);
      value := {point[1], point[2], point[3], origin[1]};
    else
      value := evaluateRow(residual, direction, weight, alpha, bracket);
    end if;
  end pyramidalPoint;

  function pyramidalTrials "Evaluate the three bracket candidates for one non-equality row"
    input Real residual, direction, weight, frictionLoss;
    input Real alpha[3];
    input Boolean friction;
    output Real values[3, 3];
  protected
    Real bound;
  algorithm
    if friction then
      bound := safeDivide(frictionLoss, weight);
      for trial in 1:3 loop
        values[trial, :] := FrictionLine.shifted(residual, direction, frictionLoss, bound, weight, alpha[trial]);
      end for;
    else
      values := unilateralBracket(residual, direction, weight, alpha);
    end if;
  end pyramidalTrials;

  function nextTrials "Compute the ordered left, right and midpoint trials"
    input Real left[4], right[4] "Cost, slope, curvature, step";
    output Real alpha[3];
  algorithm
    alpha := {subtractQuotient(left[4], left[slope], nonzero(left[curvature])),
      subtractQuotient(right[4], right[slope], nonzero(right[curvature])),
      0.5*(left[4] + right[4])};
  end nextTrials;

  function advanceBracket "Choose a converged trial or refine both bounds in Warp order"
    input Real left[4], right[4], trials[3], points[3, 3], tolerance, priorAlpha, priorImprovement;
    output Real value[11] "Two bounds, accepted step, improvement and a stop flag";
  protected
    Real lo[3], hi[3], loAlpha, hiAlpha, alpha, improvement;
    Integer accepted;
    Boolean changed;
  algorithm
    accepted := bestCandidate(points, tolerance);
    if accepted > 0 then
      lo := points[accepted, :];
      hi := lo;
      loAlpha := trials[accepted];
      hiAlpha := loAlpha;
      changed := false;
    else
      (lo, loAlpha, hi, hiAlpha, changed) := refineBracket(
        left[1:3], left[4], right[1:3], right[4], trials, points);
    end if;
    if lo[cost] < 0 or hi[cost] < 0 then
      alpha := if lo[cost] < hi[cost] then loAlpha else hiAlpha;
      improvement := -min(lo[cost], hi[cost]);
    else
      alpha := priorAlpha;
      improvement := priorImprovement;
    end if;
    value := {lo[1], lo[2], lo[3], loAlpha, hi[1], hi[2], hi[3], hiAlpha, alpha, improvement,
      if changed then 0 else 1};
  end advanceBracket;

  function prepareElliptic "Pack the scalar quadratic and the tangent projection of an elliptic contact"
    input Real residual[6], direction[6], inverseRegularization[6], friction[5], muScale;
    input Integer dimension;
    output Real quad[3, 3];
    output Real mu;
  protected
    Real u[5], v[5], uu, uv, vv, determinant, minor, weight, weightedResidual, weightedDirection;
    Real normal, uParallel, vNorm, perpendicularSquared;
    Real quadratic[3];
  algorithm
    assert(dimension == 3 or dimension == 4 or dimension == 6, "Unsupported elliptic contact dimension");
    mu := friction[1]*muScale;
    normal := residual[1];
    weight := inverseRegularization[1];
    weightedDirection := direction[1]*weight;
    quadratic := {0.5*normal*normal*weight, weightedDirection*normal, 0.5*direction[1]*weightedDirection};
    u := zeros(5);
    v := zeros(5);
    uu := 0;
    uv := 0;
    vv := 0;
    determinant := 0;
    for tangent in 1:5 loop
      if tangent >= dimension then
        break;
      end if;
      weight := inverseRegularization[tangent + 1];
      weightedResidual := weight*residual[tangent + 1];
      quadratic[1] := fusedMultiplyAdd(0.5*residual[tangent + 1], weightedResidual, quadratic[1]);
      quadratic[2] := fusedMultiplyAdd(direction[tangent + 1], weightedResidual, quadratic[2]);
      quadratic[3] := fusedMultiplyAdd((0.5*direction[tangent + 1])*weight, direction[tangent + 1], quadratic[3]);
      u[tangent] := residual[tangent + 1]*friction[tangent];
      v[tangent] := direction[tangent + 1]*friction[tangent];
      for earlier in 1:tangent - 1 loop
        minor := fusedMultiplyAdd(u[tangent], v[earlier], -u[earlier]*v[tangent]);
        determinant := fusedMultiplyAdd(minor, minor, determinant);
      end for;
      uu := fusedMultiplyAdd(u[tangent], u[tangent], uu);
      uv := fusedMultiplyAdd(u[tangent], v[tangent], uv);
      vv := fusedMultiplyAdd(v[tangent], v[tangent], vv);
    end for;
    vNorm := 0;
    uParallel := 0;
    perpendicularSquared := uu;
    if vv > 0 then
      vNorm := squareRoot(vv);
      uParallel := divide(uv, vNorm);
      perpendicularSquared := divide(determinant, vv);
    end if;
    quad[1, :] := quadratic;
    quad[2, :] := {normal*mu, direction[1]*mu, perpendicularSquared};
    quad[3, :] := {uParallel, vNorm, divide(inverseRegularization[1], (mu*mu)*fusedMultiplyAdd(mu, mu, 1))};
  end prepareElliptic;

  function evaluateElliptic "Evaluate the origin and individual Newton trials for one elliptic cone"
    input Real quad[3, 3], mu;
    input Real alpha[:];
    output Real atZero[3] "Cost, slope, and curvature at the origin";
    output Real points[size(alpha, 1), 3] "Shifted cost, slope, and curvature at each trial";
  protected
    Real cost0, tangent0, residual0;
    Integer region0;
  algorithm
    (cost0, tangent0, residual0, region0) := ellipticOrigin(quad, mu);
    atZero := ellipticAtZero(quad, mu, cost0, tangent0, residual0, region0);
    for i in 1:size(alpha, 1) loop
      points[i, :] := ellipticShifted(quad, mu, alpha[i], cost0, tangent0, residual0, region0, Trial.Individual);
    end for;
  end evaluateElliptic;

protected
  type Trial = enumeration(
    Individual "Standalone trial evaluator",
    SolverFirst "First Newton or CG point in the fused solve kernel",
    Bracket "Joint bracket candidates in the fused solve kernel")
    "CUDA evaluation sites with distinct contraction order";

  constant Integer cost = 1;
  constant Integer slope = 2;
  constant Integer curvature = 3;
  constant Integer unilateral = -1;
  constant Integer secondary = -2 "A continuation row of an elliptic contact";
  constant Real noiseEpsilon = 9.5367431640625e-7 "Eight times the binary32 epsilon";
  constant Real minimum = 1e-15 "Denominator used by MuJoCo Warp in place of zero";

  function prepareCones "Check the cone layout and cache the line data at each normal row"
    input Real residual[:], direction[size(residual, 1)], inverseRegularization[size(residual, 1)];
    input Integer activeRows, widths[size(residual, 1)];
    input Real friction[size(residual, 1), 5], muScale;
    input Integer scalarPrefix = 0 "Number of equality and dry-friction rows";
    output Real quad[size(residual, 1), 3, 3], mu[size(residual, 1)], origin[size(residual, 1), 3];
    output Integer region[size(residual, 1)];
  protected
    Integer rows = size(residual, 1);
    Integer layout[rows], width;
    Real packed[3, 3], coneSlope, cost0, tangent0, residual0;
    Integer region0;
  algorithm
    layout := EllipticCone.checkedLayout(widths, activeRows, scalarPrefix);
    quad := zeros(rows, 3, 3);
    mu := zeros(rows);
    origin := zeros(rows, 3);
    region := fill(unilateral, rows);
    for row in 1:rows loop
      if row > activeRows then
        break;
      end if;
      width := layout[row];
      if width == EllipticCone.continuation then
        region[row] := secondary;
      elseif width > 0 then
        (packed, coneSlope) := prepareElliptic(EllipticCone.gather(residual, row, width),
          EllipticCone.gather(direction, row, width), EllipticCone.gather(inverseRegularization, row, width),
          friction[row, :], muScale, width);
        (cost0, tangent0, residual0, region0) := ellipticOrigin(packed, coneSlope);
        quad[row, :, :] := packed;
        mu[row] := coneSlope;
        origin[row, :] := {cost0, tangent0, residual0};
        region[row] := region0;
      end if;
    end for;
  end prepareCones;

  function ellipticOrigin "Classify the initial point in the packed cone coordinates"
    input Real quad[3, 3], mu;
    output Real cost0, tangent0, residual0;
    output Integer region0;
  protected
    Real tangentSquared, normal, bound;
  algorithm
    normal := quad[2, 1];
    tangentSquared := fusedMultiplyAdd(quad[3, 1], quad[3, 1], quad[2, 3]);
    tangent0 := if tangentSquared > 0 then squareRoot(tangentSquared) else 0;
    residual0 := 0;
    cost0 := 0;
    if tangentSquared <= 0 then
      region0 := if normal < 0 then ConstraintState.Quadratic else ConstraintState.Satisfied;
    else
      bound := mu*tangent0;
      if normal >= bound then
        region0 := ConstraintState.Satisfied;
      elseif fusedMultiplyAdd(mu, normal, tangent0) <= 0 then
        region0 := ConstraintState.Quadratic;
      else
        region0 := ConstraintState.Cone;
        residual0 := normal - bound;
        cost0 := 0.5*quad[3, 3]*residual0*residual0;
      end if;
    end if;
    if region0 == ConstraintState.Quadratic then
      cost0 := quad[1, 1];
    end if;
  end ellipticOrigin;

  function ellipticAtZero "Evaluate the unshifted cost and derivatives at the origin"
    input Real quad[3, 3], mu, cost0, tangent0, residual0;
    input Integer region0;
    output Real values[3];
  protected
    Real tangentInverse, first, second, slope0;
  algorithm
    values := zeros(3);
    if region0 == ConstraintState.Quadratic then
      values := {cost0, quad[1, 2], 2*quad[1, 3]};
    elseif region0 == ConstraintState.Cone then
      tangentInverse := divide(1, tangent0);
      first := quad[3, 1]*quad[3, 2]*tangentInverse;
      second := divide(quad[2, 3], tangent0*tangent0)*(quad[3, 2]*quad[3, 2]*tangentInverse);
      slope0 := fusedMultiplyAdd(-mu, first, quad[2, 2]);
      values := {cost0, quad[3, 3]*residual0*slope0,
        quad[3, 3]*fusedMultiplyAdd(slope0, slope0, -((mu*residual0)*second))};
    end if;
  end ellipticAtZero;

  function ellipticShifted "Evaluate one shifted cost, slope, and curvature"
    input Real quad[3, 3], mu, alpha, cost0, tangent0, residual0;
    input Integer region0;
    input Trial evaluation;
    output Real values[3];
  protected
    Real normal, tangentParallel, tangentSquared, tangent, bound, dm, hAlpha;
    Real tangentInverse, first, second, residual, residualSlope, residualChange, tangentChange, shift, boundary;
    Integer region;
  algorithm
    if evaluation == Trial.SolverFirst then
      normal := quad[2, 1] + alpha*quad[2, 2];
      tangentParallel := quad[3, 1] + alpha*quad[3, 2];
    else
      normal := fusedMultiplyAdd(alpha, quad[2, 2], quad[2, 1]);
      tangentParallel := fusedMultiplyAdd(alpha, quad[3, 2], quad[3, 1]);
    end if;
    tangentSquared := fusedMultiplyAdd(tangentParallel, tangentParallel, quad[2, 3]);
    tangent := if tangentSquared > 0 then squareRoot(tangentSquared) else 0;
    dm := quad[3, 3];
    bound := mu*tangent;
    if normal >= bound then
      region := ConstraintState.Satisfied;
    elseif tangentSquared <= 0 or fusedMultiplyAdd(mu, normal, tangent) <= 0 then
      region := ConstraintState.Quadratic;
    else
      region := ConstraintState.Cone;
    end if;

    if region == ConstraintState.Quadratic then
      hAlpha := alpha*quad[1, 3];
      shift := if evaluation == Trial.SolverFirst then alpha*(hAlpha + quad[1, 2])
        else alpha*fusedMultiplyAdd(alpha, quad[1, 3], quad[1, 2]);
      if region0 == ConstraintState.Cone then
        boundary := fusedMultiplyAdd(mu, quad[2, 1], tangent0);
        shift := fusedMultiplyAdd(boundary, (0.5*dm)*boundary, shift);
      elseif region0 == ConstraintState.Satisfied then
        shift := 0.5*dm*fusedMultiplyAdd(mu, mu, 1)*fusedMultiplyAdd(normal, normal, max(tangentSquared, 0));
      end if;
      values := {shift, fusedMultiplyAdd(2, hAlpha, quad[1, 2]), 2*quad[1, 3]};
    elseif region == ConstraintState.Cone then
      tangentInverse := divide(1, tangent);
      first := tangentParallel*quad[3, 2]*tangentInverse;
      second := divide(quad[2, 3], tangentSquared)*(quad[3, 2]*quad[3, 2]*tangentInverse);
      residual := if evaluation == Trial.SolverFirst then normal - bound else fusedMultiplyAdd(-mu, tangent, normal);
      residualSlope := fusedMultiplyAdd(-mu, first, quad[2, 2]);
      if region0 == ConstraintState.Cone then
        tangentChange := divide(alpha*quad[3, 2]*(quad[3, 1] +
          (if evaluation == Trial.Individual then quad[3, 1] + alpha*quad[3, 2] else tangentParallel)), tangent + tangent0);
        residualChange := if evaluation == Trial.SolverFirst then fusedMultiplyAdd(-mu, tangentChange, alpha*quad[2, 2])
          else fusedMultiplyAdd(alpha, quad[2, 2], -mu*tangentChange);
        shift := 0.5*dm*residualChange*fusedMultiplyAdd(2, residual0, residualChange);
      elseif region0 == ConstraintState.Quadratic then
        boundary := fusedMultiplyAdd(mu, normal, tangent);
        shift := fusedMultiplyAdd(alpha, fusedMultiplyAdd(alpha, quad[1, 3], quad[1, 2]),
          ((-0.5*dm)*boundary)*boundary);
      else
        shift := 0.5*dm*residual*residual;
      end if;
      values := {shift, dm*residual*residualSlope,
        dm*fusedMultiplyAdd(residualSlope, residualSlope, residual*(-mu*second))};
    else
      values := {-cost0, 0, 0};
    end if;
  end ellipticShifted;

  function gaussTerms "Reduce the smooth and equality terms in lane order"
    input Real massAcceleration[:];
    input Real smoothForce[size(massAcceleration, 1)];
    input Real direction[size(massAcceleration, 1)];
    input Real massDirection[size(massAcceleration, 1)];
    input Real residual[:] = zeros(0);
    input Real rowDirection[size(residual, 1)] = zeros(size(residual, 1));
    input Real inverseRegularization[size(residual, 1)] = zeros(size(residual, 1));
    input Integer equalities = 0;
    output Real gauss[2];
  protected
    Real terms[Reduction.lanes, 2];
  algorithm
    for lane in 1:Reduction.lanes loop
      terms[lane, :] := gaussLane(massAcceleration, smoothForce, direction, massDirection, residual, rowDirection,
        inverseRegularization, equalities, lane);
    end for;
    gauss := Reduction.sumFullLanes(terms);
  end gaussTerms;

  function gaussLane "Accumulate the smooth and equality terms of one lane"
    input Real massAcceleration[:];
    input Real smoothForce[size(massAcceleration, 1)];
    input Real direction[size(massAcceleration, 1)];
    input Real massDirection[size(massAcceleration, 1)];
    input Real residual[:];
    input Real rowDirection[size(residual, 1)];
    input Real inverseRegularization[size(residual, 1)];
    input Integer equalities;
    input Integer lane;
    output Real terms[2];
  protected
    Integer axis, row;
    Real jD, jv;
  algorithm
    terms := zeros(2);
    axis := max(1, lane);
    while axis <= size(direction, 1) loop
      terms[1] := fusedMultiplyAdd(direction[axis], massAcceleration[axis] - smoothForce[axis],
        terms[1]);
      terms[2] := fusedMultiplyAdd(0.5*direction[axis], massDirection[axis], terms[2]);
      axis := axis + Reduction.lanes;
    end while;
    row := max(1, lane);
    while row <= size(residual, 1) and row <= equalities loop
      jv := rowDirection[row];
      jD := jv*inverseRegularization[row];
      terms[1] := fusedMultiplyAdd(jD, residual[row], terms[1]);
      terms[2] := fusedMultiplyAdd(0.5*jv, jD, terms[2]);
      row := row + Reduction.lanes;
    end while;
  end gaussLane;

  function evaluate "Evaluate the shifted objective, slope, curvature and initial row cost"
    input Real alpha[:];
    input Real gauss[2];
    input Real residual[:];
    input Real direction[size(residual, 1)];
    input Real inverseRegularization[size(residual, 1)];
    input Integer activeRows;
    input Trial evaluation;
    input Real coneQuad[size(residual, 1), 3, 3], coneMu[size(residual, 1)], coneOrigin[size(residual, 1), 3];
    input Integer coneRegion[size(residual, 1)];
    input Integer equalities = 0, frictionRows = 0;
    input Real frictionLoss[size(residual, 1)] = zeros(size(residual, 1));
    input Real frictionBound[size(residual, 1)] = zeros(size(residual, 1));
    output Real result[size(alpha, 1), 4];
  protected
    Real sumTerms[4];
    Real weightedAlpha;
  algorithm
    for trial in 1:size(alpha, 1) loop
      sumTerms := rowTerms(residual, direction, inverseRegularization, activeRows, alpha[trial], evaluation, false,
        coneQuad, coneMu, coneOrigin, coneRegion, equalities, frictionRows, frictionLoss, frictionBound);
      weightedAlpha := alpha[trial]*gauss[2];
      result[trial, cost] := (fusedMultiplyAdd(gauss[1], alpha[trial], alpha[trial]*weightedAlpha) + 0)
        + sumTerms[cost];
      result[trial, slope] := fusedMultiplyAdd(2, weightedAlpha, gauss[1]) + sumTerms[slope];
      result[trial, curvature] := 2*gauss[2] + sumTerms[curvature];
      result[trial, 4] := sumTerms[4];
    end for;
  end evaluate;

  function evaluateBracket "Evaluate all three bracket candidates in one lane reduction"
    input Real alpha[3];
    input Real gauss[2];
    input Real residual[:];
    input Real direction[size(residual, 1)];
    input Real inverseRegularization[size(residual, 1)];
    input Integer activeRows;
    input Real coneQuad[size(residual, 1), 3, 3], coneMu[size(residual, 1)], coneOrigin[size(residual, 1), 3];
    input Integer coneRegion[size(residual, 1)], equalities, frictionRows;
    input Real frictionLoss[size(residual, 1)], frictionBound[size(residual, 1)];
    output Real candidates[3, 3];
  protected
    Real lanes[Reduction.lanes, 9];
    Real sums[9];
    Real weightedAlpha;
    Integer first;
  algorithm
    for lane in 1:Reduction.lanes loop
      lanes[lane, :] := bracketLane(alpha, residual, direction, inverseRegularization, activeRows,
        coneQuad, coneMu, coneOrigin, coneRegion, equalities, frictionRows, frictionLoss, frictionBound, lane);
    end for;
    sums := Reduction.sumFullLanes(lanes);
    for trial in 1:3 loop
      first := 3*(trial - 1) + 1;
      weightedAlpha := alpha[trial]*gauss[2];
      candidates[trial, cost] := (fusedMultiplyAdd(gauss[1], alpha[trial], alpha[trial]*weightedAlpha) + 0)
        + sums[first];
      candidates[trial, slope] := fusedMultiplyAdd(2, weightedAlpha, gauss[1]) + sums[first + 1];
      candidates[trial, curvature] := 2*gauss[2] + sums[first + 2];
    end for;
  end evaluateBracket;

  function bracketLane "Accumulate three trials for each row assigned to this lane"
    input Real alpha[3];
    input Real residual[:];
    input Real direction[size(residual, 1)];
    input Real inverseRegularization[size(residual, 1)];
    input Integer activeRows;
    input Real coneQuad[size(residual, 1), 3, 3], coneMu[size(residual, 1)], coneOrigin[size(residual, 1), 3];
    input Integer coneRegion[size(residual, 1)], equalities, frictionRows;
    input Real frictionLoss[size(residual, 1)], frictionBound[size(residual, 1)];
    input Integer lane;
    output Real accumulated[9];
  protected
    Real terms[3, 3];
    Real before, along, weight;
    Integer row;
  algorithm
    accumulated := zeros(9);
    row := max(0, equalities) + max(1, lane);
    while row <= size(residual, 1) and row <= activeRows loop
      if row <= equalities + frictionRows then
        before := residual[row];
        along := direction[row];
        weight := inverseRegularization[row];
        for trial in 1:3 loop
          terms[trial, :] := FrictionLine.shifted(before, along, frictionLoss[row], frictionBound[row],
            weight, alpha[trial]);
        end for;
      elseif coneRegion[row] == secondary then
        terms := zeros(3, 3);
      elseif coneRegion[row] <> unilateral then
        for trial in 1:3 loop
          terms[trial, :] := ellipticShifted(coneQuad[row, :, :], coneMu[row], alpha[trial], coneOrigin[row, 1],
            coneOrigin[row, 2], coneOrigin[row, 3], coneRegion[row], Trial.Bracket);
        end for;
      else
        terms := unilateralBracket(residual[row], direction[row], inverseRegularization[row], alpha);
      end if;
      accumulated := accumulated + cat(1, terms[1, :], terms[2, :], terms[3, :]);
      row := row + Reduction.lanes;
    end while;
  end bracketLane;

  function unilateralBracket "Share the row polynomial across the bracket candidates"
    input Real rowResidual, projectedDirection, weight;
    input Real alpha[3];
    output Real terms[3, 3];
  protected
    Real quadratic, originalCost, jD, h, initialSlope, alphaH, shiftedSlope, offset;
  algorithm
    quadratic := ((0.5*weight)*rowResidual)*rowResidual;
    originalCost := if rowResidual < 0 then quadratic else 0;
    offset := quadratic - originalCost;
    jD := projectedDirection*weight;
    h := projectedDirection*jD;
    initialSlope := jD*rowResidual;
    for trial in 1:3 loop
      if fusedMultiplyAdd(alpha[trial], projectedDirection, rowResidual) < 0 then
        alphaH := alpha[trial]*h;
        shiftedSlope := fusedMultiplyAdd(0.5, alphaH, initialSlope);
        terms[trial, :] := {fusedMultiplyAdd(alpha[trial], shiftedSlope, offset), initialSlope + alphaH, h};
      else
        terms[trial, :] := {-originalCost, 0, 0};
      end if;
    end for;
  end unilateralBracket;

  function rowTerms "Reduce row terms by lane in reference row order"
    input Real residual[:];
    input Real direction[size(residual, 1)];
    input Real inverseRegularization[size(residual, 1)];
    input Integer activeRows;
    input Real alpha;
    input Trial evaluation;
    input Boolean atZero;
    input Real coneQuad[size(residual, 1), 3, 3], coneMu[size(residual, 1)], coneOrigin[size(residual, 1), 3];
    input Integer coneRegion[size(residual, 1)];
    input Integer equalities = 0, frictionRows = 0;
    input Real frictionLoss[size(residual, 1)] = zeros(size(residual, 1));
    input Real frictionBound[size(residual, 1)] = zeros(size(residual, 1));
    output Real sums[4];
  protected
    Real lanes[Reduction.lanes, 4];
  algorithm
    for lane in 1:Reduction.lanes loop
      lanes[lane, :] := rowLane(residual, direction, inverseRegularization, activeRows, alpha, evaluation, atZero,
        coneQuad, coneMu, coneOrigin, coneRegion, equalities, frictionRows, frictionLoss, frictionBound, lane);
    end for;
    sums := Reduction.sumFullLanes(lanes);
  end rowTerms;

  function rowLane "Accumulate the row terms of one lane"
    input Real residual[:];
    input Real direction[size(residual, 1)];
    input Real inverseRegularization[size(residual, 1)];
    input Integer activeRows;
    input Real alpha;
    input Trial evaluation;
    input Boolean atZero;
    input Real coneQuad[size(residual, 1), 3, 3], coneMu[size(residual, 1)], coneOrigin[size(residual, 1), 3];
    input Integer coneRegion[size(residual, 1)];
    input Integer equalities, frictionRows;
    input Real frictionLoss[size(residual, 1)];
    input Real frictionBound[size(residual, 1)];
    input Integer lane;
    output Real accumulated[4];
  protected
    Real terms[4];
    Real jD;
    Real point[3], origin[3];
    Integer row;
  algorithm
    accumulated := zeros(4);
    row := max(0, equalities) + max(1, lane);
    while row <= size(residual, 1) and row <= activeRows loop
      if row <= equalities + frictionRows then
        origin := FrictionLine.origin(residual[row], direction[row], frictionLoss[row], frictionBound[row],
          inverseRegularization[row]);
        if atZero then
          terms := {origin[1], origin[2], origin[3], 0};
        else
          point := FrictionLine.shifted(residual[row], direction[row], frictionLoss[row], frictionBound[row],
            inverseRegularization[row], alpha);
          terms := {point[1], point[2], point[3], origin[1]};
        end if;
      elseif coneRegion[row] == secondary then
        terms := zeros(4);
      elseif coneRegion[row] <> unilateral then
        if atZero then
          point := ellipticAtZero(coneQuad[row, :, :], coneMu[row], coneOrigin[row, 1], coneOrigin[row, 2],
            coneOrigin[row, 3], coneRegion[row]);
          terms := {point[1], point[2], point[3], 0};
        else
          point := ellipticShifted(coneQuad[row, :, :], coneMu[row], alpha, coneOrigin[row, 1], coneOrigin[row, 2],
            coneOrigin[row, 3], coneRegion[row], evaluation);
          terms := {point[1], point[2], point[3], coneOrigin[row, 1]};
        end if;
      elseif atZero then
        if residual[row] < 0 then
          jD := direction[row]*inverseRegularization[row];
          terms := {((0.5*inverseRegularization[row])*residual[row])*residual[row],
            jD*residual[row], direction[row]*jD, 0};
        else
          terms := zeros(4);
        end if;
      else
        terms := evaluateRow(residual[row], direction[row], inverseRegularization[row], alpha, evaluation == Trial.Bracket);
      end if;
      accumulated := accumulated + terms;
      row := row + Reduction.lanes;
    end while;
  end rowLane;

  function evaluateRow "Pyramidal unilateral row shifted by its cost at alpha equal to zero"
    input Real rowResidual;
    input Real projectedDirection;
    input Real rowWeight;
    input Real stepAlongRay;
    input Boolean shared;
    output Real values[4];
  protected
    Real quadAtZero;
    Real costAtZero;
    Real jD;
    Real h;
    Real alphaH;
    Real offset;
    Real gradAtZero;
    Real shiftedSlope;
  algorithm
    quadAtZero := ((0.5*rowWeight)*rowResidual)*rowResidual;
    costAtZero := if rowResidual < 0 then quadAtZero else 0;
    if fusedMultiplyAdd(stepAlongRay, projectedDirection, rowResidual) < 0 then
      jD := projectedDirection*rowWeight;
      h := projectedDirection*jD;
      alphaH := stepAlongRay*h;
      offset := quadAtZero - costAtZero;
      if shared then
        gradAtZero := jD*rowResidual;
        shiftedSlope := fusedMultiplyAdd(0.5, alphaH, gradAtZero);
        values := {fusedMultiplyAdd(stepAlongRay, shiftedSlope, offset), gradAtZero + alphaH, h, costAtZero};
      else
        shiftedSlope := fusedMultiplyAdd(jD, rowResidual, 0.5*alphaH);
        values := {fusedMultiplyAdd(stepAlongRay, shiftedSlope, offset), fusedMultiplyAdd(jD, rowResidual, alphaH),
          h, costAtZero};
      end if;
    else
      values := {-costAtZero, 0, 0, costAtZero};
    end if;
  end evaluateRow;

  function safeDivide
    input Real numerator;
    input Real denominator;
    output Real quotient;
  algorithm
    quotient := divide(numerator, nonzero(denominator));
  end safeDivide;

  function nonzero
    input Real denominator;
    output Real divisor;
  algorithm
    divisor := if denominator <> 0 then denominator else minimum;
  end nonzero;

  function accepts
    input Real deltaCost;
    input Real derivative;
    input Real tolerance;
    output Boolean accepted;
  algorithm
    accepted := abs(derivative) < tolerance and deltaCost < 0;
  end accepts;

  function bestCandidate
    input Real points[3, :];
    input Real tolerance;
    output Integer selected;
  protected
    Real bestCost;
  algorithm
    selected := 0;
    bestCost := 0;
    for candidate in 1:3 loop
      if accepts(points[candidate, cost], points[candidate, slope], tolerance)
          and points[candidate, cost] < bestCost then
        bestCost := points[candidate, cost];
        selected := candidate;
      end if;
    end for;
  end bestCandidate;

  function closerOnSameSide
    input Real oldSlope;
    input Real newSlope;
    output Boolean closer;
  algorithm
    closer := (oldSlope < newSlope and newSlope < 0) or (oldSlope > newSlope and newSlope > 0);
  end closerOnSameSide;

  function refineBracket
    input Real left[3];
    input Real leftAlpha;
    input Real right[3];
    input Real rightAlpha;
    input Real interval[3];
    input Real candidates[3, :];
    output Real nextLeft[3];
    output Real nextLeftAlpha;
    output Real nextRight[3];
    output Real nextRightAlpha;
    output Boolean changed;
  protected
    constant Integer leftOrder[3] = {1, 3, 2};
    constant Integer rightOrder[3] = {2, 3, 1};
    Integer index;
  algorithm
    nextLeft := left;
    nextLeftAlpha := leftAlpha;
    nextRight := right;
    nextRightAlpha := rightAlpha;
    changed := false;
    for candidate in 1:3 loop
      index := leftOrder[candidate];
      if closerOnSameSide(nextLeft[slope], candidates[index, slope]) then
        nextLeft := {candidates[index, cost], candidates[index, slope], candidates[index, curvature]};
        nextLeftAlpha := interval[index];
        changed := true;
      end if;
    end for;
    for candidate in 1:3 loop
      index := rightOrder[candidate];
      if closerOnSameSide(nextRight[slope], candidates[index, slope])
          or (index == 2 and nextRight[slope] < 0 and candidates[index, slope] > 0) then
        nextRight := {candidates[index, cost], candidates[index, slope], candidates[index, curvature]};
        nextRightAlpha := interval[index];
        changed := true;
      end if;
    end for;
  end refineBracket;

  annotation(Documentation(info = "<html>
<p>Uses the one-warp Newton and conjugate-gradient bracketing order of MuJoCo Warp
4.1 for the prepared constraint objective. Equality rows enter the smooth
quadratic in lane order. Dry-friction rows use a shifted cost across their
quadratic and linear regions. Each unilateral row has a quadratic penalty
on its negative residual and zero penalty elsewhere. The first trial and
the three bracket candidates have distinct fusion orders.</p>
<p>A concrete package supplies division, square root and subtraction
of a quotient. The CUDA reference uses binary32 with subnormal
flushing. Its compiler can contract the subtraction with the final
multiply of approximate division, so bracketing supplies that
expression as a single operation.</p>
</html>"));
end LineSearch;
