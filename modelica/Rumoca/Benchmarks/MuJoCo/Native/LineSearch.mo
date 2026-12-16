// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package LineSearch "Native primal line search"
  function minimize "Search along a unilateral primal direction"
    input Real residual[:];
    input Real direction[size(residual, 1)] "Change in residual per unit step";
    input Real inverseRegularization[size(residual, 1)];
    input Real linearCoefficient "First-order inertial cost coefficient";
    input Real quadraticCoefficient "Second-order inertial cost coefficient";
    input Real slopeTolerance;
    input Integer evaluationLimit;
    input Integer activeRows = size(residual, 1) "Length of the unilateral row prefix";
    output Real alpha;
    output Real improvement;
    output Integer evaluations;
  algorithm
    (alpha, improvement, evaluations) := search(function evaluateUnilateral(residual = residual,
      direction = direction, inverseRegularization = inverseRegularization,
      linearCoefficient = linearCoefficient, quadraticCoefficient = quadraticCoefficient, activeRows = activeRows),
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

  function evaluateUnilateral "Evaluate shifted cost and derivatives with native lane grouping"
    input Real alpha;
    input Real residual[:];
    input Real direction[:];
    input Real inverseRegularization[:];
    input Real linearCoefficient;
    input Real quadraticCoefficient;
    input Integer activeRows;
    output Real point[4];
  protected
    Integer n = size(residual, 1);
    Integer groups = div(activeRows, 4);
    Integer prefix = 4*groups;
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
  algorithm
    linear := linearCoefficient;
    quadratic := quadraticCoefficient;
    cost := 0;
    slope := 0;
    curvature := 0;
    if groups > 0 then
      costs := zeros(4);
      slopes := fill(0.25*(2*alpha*quadratic + linear), 4);
      curvatures := zeros(4);
      for group in 1:div(n, 4) loop
        if group > groups then
          break;
        end if;
        for lane in 1:4 loop
          row := 4*(group - 1) + lane;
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
        start := residual[k];
        step := alpha*direction[k];
        x := start + step;
        d := inverseRegularization[k];
        if x < 0 then
          djv := d*direction[k];
          slope := slope + x*djv;
          curvature := curvature + direction[k]*djv;
          cost := cost + (if start < 0 then 0.5*d*step*(start + x) else 0.5*d*x*x);
        elseif start < 0 then
          cost := cost - 0.5*d*start*start;
        end if;
      end if;
    end for;
    cost := cost + (alpha*alpha*quadratic + alpha*linear);
    slope := slope + (2*alpha*quadratic + linear);
    curvature := curvature + 2*quadratic;
    point := {alpha, cost, slope, if curvature <= 0 then 1e-15 else curvature};
  end evaluateUnilateral;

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
    cost := cost + (alpha*alpha*quadraticCoefficient + alpha*linearCoefficient);
    slope := slope + (2*alpha*quadraticCoefficient + linearCoefficient);
    curvature := curvature + 2*quadraticCoefficient;
    point := {alpha, cost, slope, if curvature <= 0 then 1e-15 else curvature};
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
