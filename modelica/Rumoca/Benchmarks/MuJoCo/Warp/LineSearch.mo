// SPDX-License-Identifier: Apache-2.0
// Derived from MuJoCo Warp 4.1.0, Copyright 2025 The Newton Developers.
within Rumoca.Benchmarks.MuJoCo.Warp;
partial package LineSearch "One-warp line search for unilateral rows"
  import Rumoca.MathUtilities.fusedMultiplyAdd;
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

  function search "Choose a step from the shifted scalar objective"
    extends searchInterface;
  protected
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
    Real candidates[3, 4];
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
    gauss := gaussTerms(massAcceleration, smoothForce, direction, massDirection);
    if useNewton then
      firstAlpha := gradScale;
      trial := evaluate({firstAlpha}, gauss, residual, rowDirection, inverseRegularization, activeRows, false);
      atZero := {0, -safeDivide(decrement, gradScale), safeDivide(decrement, gradScale*gradScale)};
      rowCurvature := fusedMultiplyAdd(-2, gauss[2], atZero[curvature]);
      rowCost := trial[1, 4];
    else
      initialRows := rowTerms(residual, rowDirection, inverseRegularization, activeRows, 0, false, true);
      trial := zeros(1, 4);
      rowCost := initialRows[cost];
      rowCurvature := initialRows[curvature];
      atZero := {0, gauss[1] + initialRows[slope], 2*gauss[2] + rowCurvature};
      firstAlpha := -safeDivide(atZero[slope], atZero[curvature]);
    end if;
    magnitude := squareRoot(2*max(rowCost, 0)*max(rowCurvature, 0)) + abs(gauss[1]);
    noise := noiseEpsilon*magnitude;
    acceptTolerance := max(divide((tolerance*lineTolerance)*squareRoot(directionSquared), inertiaScale), noise);
    floor := if useNewton then noiseEpsilon*max(1, safeDivide(magnitude, atZero[curvature])) else 0;
    alpha := 0;
    improvement := 0;
    if abs(atZero[slope]) >= noise then
      if not useNewton then
        trial := evaluate({firstAlpha}, gauss, residual, rowDirection, inverseRegularization, activeRows, false);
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
          candidates := evaluate(interval, gauss, residual, rowDirection, inverseRegularization, activeRows, true);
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

protected
  constant Integer cost = 1;
  constant Integer slope = 2;
  constant Integer curvature = 3;
  constant Real noiseEpsilon = 9.5367431640625e-7 "Eight times the binary32 epsilon";
  constant Real minimum = 1e-15 "Denominator used by MuJoCo Warp in place of zero";

  function gaussTerms "Reduce the slope and quadratic coefficient of the smooth objective"
    input Real massAcceleration[:];
    input Real smoothForce[size(massAcceleration, 1)];
    input Real direction[size(massAcceleration, 1)];
    input Real massDirection[size(massAcceleration, 1)];
    output Real gauss[2];
  protected
    Real terms[Reduction.lanes, 2];
    Integer axis;
  algorithm
    terms := zeros(Reduction.lanes, 2);
    for lane in 1:Reduction.lanes loop
      for batch in 1:div(size(direction, 1) + Reduction.lanes - 1, Reduction.lanes) loop
        axis := lane + (batch - 1)*Reduction.lanes;
        if axis > size(direction, 1) then
          break;
        end if;
        terms[lane, 1] := fusedMultiplyAdd(direction[axis], massAcceleration[axis] - smoothForce[axis],
          terms[lane, 1]);
        terms[lane, 2] := fusedMultiplyAdd(0.5*direction[axis], massDirection[axis], terms[lane, 2]);
      end for;
    end for;
    gauss := Reduction.sumLanes(terms);
  end gaussTerms;

  function evaluate "Evaluate the shifted objective, slope, curvature and initial row cost"
    input Real alpha[:];
    input Real gauss[2];
    input Real residual[:];
    input Real direction[size(residual, 1)];
    input Real inverseRegularization[size(residual, 1)];
    input Integer activeRows;
    input Boolean shared "Use the rounding of the jointly evaluated bracket candidates";
    output Real result[size(alpha, 1), 4];
  protected
    Real sumTerms[4];
    Real weightedAlpha;
  algorithm
    for trial in 1:size(alpha, 1) loop
      sumTerms := rowTerms(residual, direction, inverseRegularization, activeRows, alpha[trial], shared, false);
      weightedAlpha := alpha[trial]*gauss[2];
      result[trial, cost] := (fusedMultiplyAdd(gauss[1], alpha[trial], alpha[trial]*weightedAlpha) + 0)
        + sumTerms[cost];
      result[trial, slope] := fusedMultiplyAdd(2, weightedAlpha, gauss[1]) + sumTerms[slope];
      result[trial, curvature] := 2*gauss[2] + sumTerms[curvature];
      result[trial, 4] := sumTerms[4];
    end for;
  end evaluate;

  function rowTerms "Reduce the unilateral terms by lane in reference row order"
    input Real residual[:];
    input Real direction[size(residual, 1)];
    input Real inverseRegularization[size(residual, 1)];
    input Integer activeRows;
    input Real alpha;
    input Boolean shared;
    input Boolean atZero;
    output Real sums[4];
  protected
    Real lanes[Reduction.lanes, 4];
    Real terms[4];
    Real jD;
    Integer row;
  algorithm
    lanes := zeros(Reduction.lanes, 4);
    for lane in 1:Reduction.lanes loop
      for batch in 1:div(size(residual, 1) + Reduction.lanes - 1, Reduction.lanes) loop
        row := lane + (batch - 1)*Reduction.lanes;
        if row > activeRows or row > size(residual, 1) then
          break;
        end if;
        if atZero then
          if residual[row] < 0 then
            jD := direction[row]*inverseRegularization[row];
            terms := {((0.5*inverseRegularization[row])*residual[row])*residual[row],
              jD*residual[row], direction[row]*jD, 0};
          else
            terms := zeros(4);
          end if;
        else
          terms := evaluateRow(residual[row], direction[row], inverseRegularization[row], alpha, shared);
        end if;
        for item in 1:4 loop
          lanes[lane, item] := lanes[lane, item] + terms[item];
        end for;
      end for;
    end for;
    sums := Reduction.sumLanes(lanes);
  end rowTerms;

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
    input Real points[3, 4];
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
    input Real candidates[3, 4];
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
4.1 for a unilateral constraint objective. Each row has a quadratic penalty
on its negative residual and zero penalty elsewhere. The first trial and
the three bracket candidates have distinct fusion orders.</p>
<p>A concrete package supplies division, square root and subtraction
of a quotient. The CUDA reference uses binary32 with subnormal
flushing. Its compiler can contract the subtraction with the final
multiply of approximate division, so bracketing supplies that
expression as a single operation.</p>
</html>"));
end LineSearch;
