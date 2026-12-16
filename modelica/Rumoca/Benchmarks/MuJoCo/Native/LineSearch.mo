// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package LineSearch "Native primal line search"
  function minimize "Search along a direction with scalar constraint rows"
    input Real residual[:];
    input Real direction[size(residual, 1)] "Change in residual per unit step";
    input Real inverseRegularization[size(residual, 1)];
    input Real linearCoefficient "First-order inertial cost coefficient";
    input Real quadraticCoefficient "Second-order inertial cost coefficient";
    input Real slopeTolerance;
    input Integer evaluationLimit;
    input Integer activeRows = size(residual, 1) "Length of the active row prefix";
    input Integer equalities = 0 "Number of leading equality rows";
    input Integer frictionRows = 0 "Number of dry-friction rows after the equalities";
    input Real regularization[size(residual, 1)] = zeros(size(residual, 1));
    input Real frictionLoss[size(residual, 1)] = zeros(size(residual, 1));
    output Real alpha;
    output Real improvement;
    output Integer evaluations;
  protected
    Real gauss[2];
  algorithm
    gauss := foldEqualities(residual, direction, inverseRegularization, equalities,
      {linearCoefficient, quadraticCoefficient});
    (alpha, improvement, evaluations) := search(function evaluateScalarRows(residual = residual,
      direction = direction, inverseRegularization = inverseRegularization,
      regularization = regularization, frictionLoss = frictionLoss, equalities = equalities,
      frictionRows = frictionRows, gauss = gauss, activeRows = activeRows),
      slopeTolerance, evaluationLimit);
  end minimize;

  function minimizeElliptic "Search along a primal direction for one elliptic contact"
    input Real residual[:];
    input Real direction[size(residual, 1)];
    input Real inverseRegularization[size(residual, 1)];
    input Real friction[max(1, size(residual, 1) - 1)];
    input Real mu;
    input Real linearCoefficient, quadraticCoefficient;
    input Real slopeTolerance;
    input Integer evaluationLimit;
    output Real alpha, improvement;
    output Integer evaluations;
  protected
    Real quadratic[3], normal, normalVelocity, magnitude, coefficient;
    Real tangent[size(friction, 1)], tangentVelocity[size(friction, 1)];
  algorithm
    if size(residual, 1) == 1 then
      (alpha, improvement, evaluations) := minimize(residual, direction, inverseRegularization,
        linearCoefficient, quadraticCoefficient, slopeTolerance, evaluationLimit);
    else
      (quadratic, normal, normalVelocity, magnitude, coefficient, tangent, tangentVelocity) :=
        EllipticCone.prepareDirection(residual, direction, inverseRegularization, friction, mu);
      (alpha, improvement, evaluations) := search(function evaluateElliptic(quadratic = quadratic,
        normal = normal, normalVelocity = normalVelocity, magnitude = magnitude, coefficient = coefficient,
        mu = mu, tangent = tangent, tangentVelocity = tangentVelocity,
        linearCoefficient = linearCoefficient, quadraticCoefficient = quadraticCoefficient),
        slopeTolerance, evaluationLimit);
    end if;
  end minimizeElliptic;

  function minimizeMixed "Search a checked sequence of scalar rows and elliptic contact blocks"
    input Real residual[:], direction[size(residual, 1)], inverseRegularization[size(residual, 1)];
    input Real regularization[size(residual, 1)], frictionLoss[size(residual, 1)];
    input Integer equalities, frictionRows, activeRows, unilateralEnd;
    input Integer layout[size(residual, 1)], lineBatches[size(residual, 1)];
    input Real friction[size(residual, 1), 5], mu[size(residual, 1)];
    input Real linearCoefficient, quadraticCoefficient, slopeTolerance;
    input Integer evaluationLimit;
    output Real alpha, improvement;
    output Integer evaluations;
  protected
    Integer rows = size(residual, 1);
    Integer width;
    Real gauss[2], packed[rows, 7], tangent[rows, 5], tangentVelocity[rows, 5];
    Real quadratic[3], normal, normalVelocity, magnitude, coefficient;
    Real coneTangent[5], coneVelocity[5];
  algorithm
    gauss := foldEqualities(residual, direction, inverseRegularization, equalities,
      {linearCoefficient, quadraticCoefficient});
    packed := zeros(rows, 7);
    tangent := zeros(rows, 5);
    tangentVelocity := zeros(rows, 5);
    for row in 1:rows loop
      if row > activeRows then
        break;
      end if;
      width := layout[row];
      if width > 0 then
        (quadratic, normal, normalVelocity, magnitude, coefficient, coneTangent, coneVelocity) :=
          EllipticCone.prepareDirection(ConeLayout.gather(residual, row, width),
            ConeLayout.gather(direction, row, width), ConeLayout.gather(inverseRegularization, row, width),
            friction[row, :], mu[row], width);
        packed[row, :] := cat(1, quadratic, {normal, normalVelocity, magnitude, coefficient});
        tangent[row, :] := coneTangent;
        tangentVelocity[row, :] := coneVelocity;
      end if;
    end for;
    (alpha, improvement, evaluations) := search(function evaluateMixed(residual = residual,
      direction = direction, inverseRegularization = inverseRegularization, regularization = regularization,
      frictionLoss = frictionLoss, gauss = gauss, equalities = equalities, frictionRows = frictionRows,
      activeRows = activeRows, unilateralEnd = unilateralEnd, layout = layout, lineBatches = lineBatches,
      packed = packed, tangent = tangent, tangentVelocity = tangentVelocity, mu = mu), slopeTolerance, evaluationLimit);
  end minimizeMixed;

protected
  partial function Objective "Evaluate the shifted objective and its derivatives"
    input Real alpha;
    output Real point[4] "Step, cost, slope, and curvature";
  end Objective;

  function search "Search along a primal direction using the selected objective"
    input Objective evaluate;
    input Real slopeTolerance;
    input Integer evaluationLimit;
    output Real alpha, improvement;
    output Integer evaluations;
  protected
    Real first[4];
    Real current[4];
    Real previous[4];
    Integer orientation;
    Integer steps;
    Boolean bracketed;
    Boolean accepted;
    Boolean searching;
    Boolean inBracket;
    Real proposal;
  algorithm
    first := evaluate(0);
    current := evaluate(newton(first));
    evaluations := 2;
    accepted := abs(current[Slope]) < slopeTolerance and (current[Alpha] == 0 or current[Cost] < 0);
    orientation := if current[Slope] < 0 then 1 else -1;
    bracketed := opposite(first[Slope], current[Slope]);
    previous := first;
    steps := 0;
    searching := not accepted;
    for pass in 1:evaluationLimit loop
      if searching and current[Slope]*orientation <= -slopeTolerance and evaluations < evaluationLimit then
        proposal := newton(current);
        inBracket := not bracketed or (steps < 2
          and inside(proposal, min(0, current[Alpha]), max(0, current[Alpha])));
        searching := inBracket;
        if inBracket then
          previous := current;
          steps := steps + 1;
          current := evaluate(proposal);
          evaluations := evaluations + 1;
          accepted := abs(current[Slope]) < slopeTolerance and current[Cost] < 0;
          searching := not accepted;
        end if;
      end if;
    end for;
    if accepted or (not bracketed and current[Slope]*orientation < 0 and evaluations >= evaluationLimit) then
      alpha := current[Alpha];
      improvement := -current[Cost];
    else
      if bracketed and current[Slope]*orientation < 0 then
        previous := first;
      end if;
      (alpha, improvement, evaluations) := searchBracket(current, previous, evaluate,
        slopeTolerance, evaluationLimit, evaluations);
    end if;
  end search;

  constant Integer Newton = 0;
  constant Integer Secant = 1;
  constant Integer Midpoint = 2;

  constant Integer Alpha = 1;
  constant Integer Cost = 2;
  constant Integer Slope = 3;
  constant Integer Curvature = 4;

  function foldEqualities "Fold equality quadratics into the smooth coefficients in native lane order"
    input Real residual[:], direction[size(residual, 1)], inverseRegularization[size(residual, 1)];
    input Integer equalities;
    input Real gauss[2];
    output Real coefficients[2];
  protected
    Integer prefix = 4*div(equalities, 4);
    Real linear[4], quadratic[4], jv, d;
    Integer row;
  algorithm
    coefficients := gauss;
    if equalities > 0 then
      linear := zeros(4);
      quadratic := zeros(4);
      for group in 1:div(size(residual, 1), 4) loop
        if 4*group > prefix then
          break;
        end if;
        for lane in 1:4 loop
          row := 4*(group - 1) + lane;
          jv := direction[row];
          d := inverseRegularization[row];
          linear[lane] := linear[lane] + jv*(d*residual[row]);
          quadratic[lane] := quadratic[lane] + 0.5*(jv*d*jv);
        end for;
      end for;
      coefficients := {gauss[1] + laneSum(linear), gauss[2] + laneSum(quadratic)};
      for tail in 1:3 loop
        row := prefix + tail;
        if row > equalities then
          break;
        end if;
        jv := direction[row];
        d := inverseRegularization[row];
        coefficients[1] := coefficients[1] + jv*(d*residual[row]);
        coefficients[2] := coefficients[2] + 0.5*(jv*d*jv);
      end for;
    end if;
  end foldEqualities;

  function frictionZone "Classify the linear and quadratic parts of a friction row"
    input Real value, bound;
    output Integer zone;
  algorithm
    zone := if value <= -bound then -1 elseif value < bound then 0 else 1;
  end frictionZone;

  function frictionCost "Evaluate the absolute cost for an already classified friction row"
    input Real value, loss, bound, inverseRegularization;
    input Integer zone;
    output Real cost;
  algorithm
    cost := if zone == 0 then 0.5*inverseRegularization*value*value
      elseif zone < 0 then loss*(-0.5*bound - value) else loss*(-0.5*bound + value);
  end frictionCost;

  function frictionTerms "Accumulate shifted dry-friction cost and derivatives in row order"
    input Real alpha, residual[:], direction[size(residual, 1)], inverseRegularization[size(residual, 1)];
    input Real regularization[size(residual, 1)], frictionLoss[size(residual, 1)];
    input Integer equalities, frictionRows;
    output Real cost, slope, curvature;
  protected
    Real start, x, jv, loss, bound, d, change;
    Integer row, startZone, zone;
  algorithm
    cost := 0;
    slope := 0;
    curvature := 0;
    for offset in 1:size(residual, 1) loop
      if offset > frictionRows then
        break;
      end if;
      row := equalities + offset;
      start := residual[row];
      jv := direction[row];
      x := start + alpha*jv;
      d := inverseRegularization[row];
      loss := frictionLoss[row];
      bound := regularization[row]*loss;
      startZone := frictionZone(start, bound);
      zone := frictionZone(x, bound);
      if startZone <> zone then
        change := frictionCost(x, loss, bound, d, zone) - frictionCost(start, loss, bound, d, startZone);
      elseif zone == 0 then
        change := 0.5*d*(x - start)*(x + start);
      elseif zone < 0 then
        change := loss*(start - x);
      else
        change := loss*(x - start);
      end if;
      cost := cost + change;
      if zone == 0 then
        slope := slope + d*x*jv;
        curvature := curvature + d*jv*jv;
      elseif zone < 0 then
        slope := slope + (-loss)*jv;
      else
        slope := slope + loss*jv;
      end if;
    end for;
  end frictionTerms;

  function evaluateScalarRows "Evaluate shifted cost and derivatives with native lane grouping"
    input Real alpha;
    input Real residual[:];
    input Real direction[:];
    input Real inverseRegularization[:];
    input Real regularization[:], frictionLoss[:], gauss[2];
    input Integer equalities, frictionRows, activeRows;
    output Real point[4];
  protected
    Real totals[3], remaining[2];
  algorithm
    (totals, remaining) := scalarPrefixTerms(alpha, residual, direction, inverseRegularization,
      regularization, frictionLoss, gauss, equalities, frictionRows, activeRows);
    point := finishPoint(alpha, totals, remaining);
  end evaluateScalarRows;

  function scalarPrefixTerms "Accumulate friction and the unilateral rows before the cone suffix"
    input Real alpha, residual[:], direction[:], inverseRegularization[:];
    input Real regularization[:], frictionLoss[:], gauss[2];
    input Integer equalities, frictionRows, activeRows;
    output Real totals[3], remaining[2];
  protected
    Integer n = size(residual, 1);
    Integer scalarPrefix = equalities + frictionRows;
    Integer groups = div(activeRows - scalarPrefix, 4);
    Integer prefix = scalarPrefix + 4*groups;
    Real linear;
    Real quadratic;
    Real cost;
    Real slope;
    Real curvature;
    Real costs[4];
    Real slopes[4];
    Real curvatures[4];
    Integer row;
    Integer k;
    Real start;
    Real step;
    Real x;
    Real d;
    Real djv;
    Real a;
    Real b;
    Real tailTerms[3];
  algorithm
    linear := gauss[1];
    quadratic := gauss[2];
    (cost, slope, curvature) := frictionTerms(alpha, residual, direction, inverseRegularization,
      regularization, frictionLoss, equalities, frictionRows);
    if groups > 0 then
      costs := zeros(4);
      slopes := fill(0.25*(2*alpha*quadratic + linear), 4);
      curvatures := zeros(4);
      for group in 1:div(n, 4) loop
        if group > groups then
          break;
        end if;
        for lane in 1:4 loop
          row := scalarPrefix + 4*(group - 1) + lane;
          start := residual[row];
          step := alpha*direction[row];
          x := start + step;
          d := inverseRegularization[row];
          djv := d*direction[row];
          slopes[lane] := slopes[lane] + (if x < 0 then x*djv else 0);
          curvatures[lane] := curvatures[lane] + (if x < 0 then direction[row]*djv else 0);
          a := if x < 0 then (if start < 0 then step else x) else 0 - start;
          b := if x < 0 then (if start < 0 then start + x else x) else start;
          costs[lane] := costs[lane] + (if x < 0 or start < 0 then 0.5*(d*(a*b)) else 0);
        end for;
      end for;
      cost := cost + (laneSum(costs) + alpha*(alpha*quadratic + linear));
      slope := slope + laneSum(slopes);
      curvature := curvature + (laneSum(curvatures) + 2*quadratic);
      linear := 0;
      quadratic := 0;
    end if;

    for tail in 1:3 loop
      k := prefix + tail;
      if k <= activeRows then
        tailTerms := unilateralTerms(alpha, residual[k], direction[k], inverseRegularization[k]);
        cost := cost + tailTerms[1];
        slope := slope + tailTerms[2];
        curvature := curvature + tailTerms[3];
      end if;
    end for;
    totals := {cost, slope, curvature};
    remaining := {linear, quadratic};
  end scalarPrefixTerms;

  function unilateralTerms "Evaluate the scalar tail formula for a unilateral row"
    input Real alpha, start, direction, inverseRegularization;
    output Real terms[3];
  protected
    Real step, x, weighted, cost;
  algorithm
    step := alpha*direction;
    x := start + step;
    if x < 0 then
      weighted := inverseRegularization*direction;
      cost := if start < 0 then 0.5*inverseRegularization*step*(start + x)
        else 0.5*inverseRegularization*x*x;
      terms := {cost, x*weighted, direction*weighted};
    elseif start < 0 then
      terms := {-0.5*inverseRegularization*start*start, 0, 0};
    else
      terms := zeros(3);
    end if;
  end unilateralTerms;

  function evaluateMixed "Evaluate scalar and elliptic line terms in native run order"
    input Real alpha, residual[:], direction[:], inverseRegularization[:];
    input Real regularization[:], frictionLoss[:], gauss[2];
    input Integer equalities, frictionRows, activeRows, unilateralEnd;
    input Integer layout[:], lineBatches[:];
    input Real packed[:, 7], tangent[:, 5], tangentVelocity[:, 5], mu[:];
    output Real point[4];
  protected
    Integer nextRow, contactRow, count, width, batch;
    Boolean threeRowRun;
    Real totals[3], remaining[2], lanes[4, 3], contribution[3];
    Real cost, slope, curvature;
  algorithm
    (totals, remaining) := scalarPrefixTerms(alpha, residual, direction, inverseRegularization,
      regularization, frictionLoss, gauss, equalities, frictionRows, unilateralEnd);
    nextRow := unilateralEnd + 1;
    lanes := zeros(4, 3);
    threeRowRun := false;
    for row in 1:size(layout, 1) loop
      if row > activeRows then
        break;
      end if;
      if row == nextRow then
        batch := lineBatches[row];
        if batch <> 3 and threeRowRun then
          totals := totals + {laneSum(lanes[:, 1]), laneSum(lanes[:, 2]), laneSum(lanes[:, 3])};
          lanes := zeros(4, 3);
        end if;
        threeRowRun := batch == 3;
        width := layout[row];
        if width > 0 then
          count := if batch > 0 then 4 else 1;
          for lane in 1:4 loop
            if lane > count then
              break;
            end if;
            contactRow := row + (lane - 1)*width;
            (cost, slope, curvature) := EllipticCone.evaluateDirection(alpha, packed[contactRow, 1:3],
              packed[contactRow, 4], packed[contactRow, 5], packed[contactRow, 6], packed[contactRow, 7],
              mu[contactRow], tangent[contactRow, :], tangentVelocity[contactRow, :], width - 1, threeRowRun);
            contribution := {cost, slope, curvature};
            if threeRowRun then
              lanes[lane, :] := lanes[lane, :] + contribution;
            else
              totals := totals + contribution;
            end if;
          end for;
          nextRow := row + count*width;
        else
          contribution := unilateralTerms(alpha, residual[row], direction[row], inverseRegularization[row]);
          totals := totals + contribution;
          nextRow := row + 1;
        end if;
      end if;
    end for;
    if threeRowRun then
      totals := totals + {laneSum(lanes[:, 1]), laneSum(lanes[:, 2]), laneSum(lanes[:, 3])};
    end if;
    point := finishPoint(alpha, totals, remaining);
  end evaluateMixed;

  function finishPoint "Add the remaining smooth quadratic after the constraint terms"
    input Real alpha, totals[3], gauss[2];
    output Real point[4];
  protected
    Real cost, slope, curvature;
  algorithm
    cost := totals[1] + (alpha*alpha*gauss[2] + alpha*gauss[1]);
    slope := totals[2] + (2*alpha*gauss[2] + gauss[1]);
    curvature := totals[3] + 2*gauss[2];
    point := {alpha, cost, slope, if curvature <= 0 then 1e-15 else curvature};
  end finishPoint;

  function evaluateElliptic "Add the inertial quadratic to one scalar elliptic contact"
    input Real alpha, quadratic[3];
    input Real normal, normalVelocity, magnitude, coefficient, mu;
    input Real tangent[:], tangentVelocity[:];
    input Real linearCoefficient, quadraticCoefficient;
    output Real point[4];
  protected
    Real cost, slope, curvature;
  algorithm
    (cost, slope, curvature) := EllipticCone.evaluateDirection(alpha, quadratic, normal, normalVelocity,
      magnitude, coefficient, mu, tangent, tangentVelocity);
    point := finishPoint(alpha, {cost, slope, curvature}, {linearCoefficient, quadraticCoefficient});
  end evaluateElliptic;

  function laneSum "Reduce four independent lanes"
    input Real lanes[4];
    output Real sum;
  algorithm
    sum := (lanes[1] + lanes[3]) + (lanes[2] + lanes[4]);
  end laneSum;

  function newton "Compute the next Newton point"
    input Real point[4];
    output Real proposal;
  algorithm
    proposal := point[Alpha] - point[Slope]/point[Curvature];
  end newton;

  function opposite "Check for strictly opposite derivatives"
    input Real slope1;
    input Real slope2;
    output Boolean result;
  algorithm
    result := (slope1 < 0 and slope2 > 0) or (slope1 > 0 and slope2 < 0);
  end opposite;

  function inside "Check whether an evaluation point is strictly inside the bracket"
    input Real proposal;
    input Real lo;
    input Real hi;
    output Boolean result;
  algorithm
    result := proposal > lo and proposal < hi;
  end inside;

  function better "Choose the point of lower cost, breaking ties by absolute slope"
    input Real a[4];
    input Real b[4];
    output Real result[4];
  algorithm
    result := if a[Cost] < b[Cost] or (a[Cost] == b[Cost] and abs(a[Slope]) <= abs(b[Slope])) then a else b;
  end better;

  function accept "Publish only a point that lowers the shifted objective"
    input Real point[4];
    output Real alpha;
    output Real improvement;
  algorithm
    alpha := if point[Cost] < 0 then point[Alpha] else 0;
    improvement := if point[Cost] < 0 then -point[Cost] else 0;
  end accept;

  function searchBracket "Use in-bracket Newton, damped secant, and midpoint steps"
    input Real current[4];
    input Real previous[4];
    input Objective evaluate;
    input Real slopeTolerance;
    input Integer evaluationLimit;
    input Integer evaluationsSoFar;
    output Real alpha;
    output Real improvement;
    output Integer evaluations;
  protected
    Real left[4];
    Real right[4];
    Real candidate[4];
    Real terminal[4];
    Real weightLeft = 1;
    Real weightRight = 1;
    Integer tier = Newton;
    Integer streak = 0;
    Real lo;
    Real hi;
    Real width;
    Real mid;
    Real proposal;
    Real candidateLeft;
    Real candidateRight;
    Real slopeLeft;
    Real slopeRight;
    Real denominator;
    Real originSlope;
    Boolean triedLeft;
    Boolean triedRight;
    Boolean validLeft;
    Boolean validRight;
    Boolean usedMidpoint;
    Boolean usedNewton;
    Boolean fromLeft;
    Boolean flipped;
    Boolean selected = false;
    Boolean bracketed;
  algorithm
    evaluations := evaluationsSoFar;
    bracketed := opposite(current[Slope], previous[Slope]);
    triedLeft := not (current[Alpha] < previous[Alpha]);
    triedRight := not triedLeft;
    left := if triedLeft then previous else current;
    right := if triedLeft then current else previous;
    terminal := current;

    for pass in 1:evaluationLimit loop
      if bracketed and not selected and evaluations < evaluationLimit then
        lo := left[Alpha];
        hi := right[Alpha];
        width := hi - lo;
        mid := 0.5*(lo + hi);
        if width <= 0 or mid <= lo or mid >= hi then
          terminal := better(left, right);
          selected := true;
        else
          proposal := mid;
          usedMidpoint := false;
          usedNewton := false;
          fromLeft := false;
          originSlope := 0;
          if tier == Newton then
            candidateLeft := if triedLeft then 0 else newton(left);
            candidateRight := if triedRight then 0 else newton(right);
            validLeft := not triedLeft and inside(candidateLeft, lo, hi);
            validRight := not triedRight and inside(candidateRight, lo, hi);
            if validLeft and (not validRight or -left[Slope] <= right[Slope]) then
              proposal := candidateLeft;
              triedLeft := true;
              usedNewton := true;
              fromLeft := true;
              originSlope := -left[Slope];
            elseif validRight then
              proposal := candidateRight;
              triedRight := true;
              usedNewton := true;
              originSlope := right[Slope];
            else
              tier := Secant;
            end if;
          end if;
          if tier == Secant then
            slopeLeft := weightLeft*left[Slope];
            slopeRight := weightRight*right[Slope];
            denominator := slopeRight - slopeLeft;
            proposal := if denominator > 1e-15 then lo + min(0.9, max(0.1, -slopeLeft/denominator))*width else mid;
            usedMidpoint := not (denominator > 1e-15 and inside(proposal, lo, hi));
            if usedMidpoint then
              proposal := mid;
            end if;
          elseif tier == Midpoint then
            usedMidpoint := true;
          end if;

          candidate := evaluate(proposal);
          evaluations := evaluations + 1;
          if abs(candidate[Slope]) < slopeTolerance or candidate[Slope] == 0 then
            terminal := candidate;
            selected := true;
          elseif candidate[Slope] <= left[Slope] or candidate[Slope] >= right[Slope] then
            if usedMidpoint or proposal == mid then
              terminal := candidate;
              selected := true;
            else
              tier := Midpoint;
            end if;
          else
            if candidate[Slope] < 0 then
              left := candidate;
              triedLeft := false;
              weightLeft := 1;
              if weightRight > 1e-15 then
                weightRight := weightRight*0.5;
              end if;
            else
              right := candidate;
              triedRight := false;
              weightRight := 1;
              if weightLeft > 1e-15 then
                weightLeft := weightLeft*0.5;
              end if;
            end if;
            if usedMidpoint or right[Alpha] - left[Alpha] <= 0.5*width then
              tier := Newton;
              streak := 0;
            elseif usedNewton then
              streak := streak + 1;
              flipped := if fromLeft then candidate[Slope] > 0 else candidate[Slope] < 0;
              if not (flipped or abs(candidate[Slope]) <= 0.5*originSlope) or streak >= 3 then
                tier := Secant;
              end if;
            else
              tier := Midpoint;
            end if;
          end if;
        end if;
      end if;
    end for;
    (alpha, improvement) := accept(if selected then terminal
      else if bracketed then better(left, right) else better(current, previous));
  end searchBracket;

  annotation(Documentation(info = "<html>
<p>Implements MuJoCo 4.1's native search using shifted cost, one-sided
Newton steps, and a bracketed Newton, secant, and midpoint search.
Unilateral rows and individual elliptic contacts use the same step
selection with their respective objective evaluation. The slope
tolerance is in search-coordinate units. The inertial coefficients
exclude the constant term of the objective.</p>
<p>See <a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_solver.c\">the native solver</a>.</p>
</html>"));
end LineSearch;
