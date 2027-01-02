// SPDX-License-Identifier: Apache-2.0
// Based on the primal line search in MuJoCo 3.11.0, engine_solver.c.
// Copyright 2021 DeepMind Technologies Limited
// https://github.com/google-deepmind/mujoco/blob/b85fdca54f0e0038b804af146a0b4e94199e00d0/src/engine/engine_solver.c
within Rumoca.Collision;
package PrimalLineSearch "Bracketed Newton search for unilateral and dry friction rows"
  function minimize "Search along a generalized acceleration direction"
    input Real inertialSlope;
    input Real inertialCurvature;
    input Real residual[:];
    input Real direction[size(residual, 1)] "Change in row residual per unit step";
    input Real regularization[size(residual, 1)];
    input Real frictionLimit[size(residual, 1)];
    input Real slopeTolerance;
    input Integer evaluations = 56;
    input Integer activeRows = size(residual, 1);
    output Real alpha;
    output Real improvement;
  protected
    Real movingRows[size(residual, 1), 8];
    Integer movingCount;
    Real inverse;
    Real weightedResidual;
    Real start[4];
    Real current[4];
    Real previous[4];
    Real currentNewton[4];
    Real previousNewton[4];
    Real candidates[3, 4];
    Integer sampled;
    Integer orientation;
    Integer best;
    Real proposal;
    Boolean movedCurrent;
    Boolean movedPrevious;
  algorithm
    alpha := 0;
    improvement := 0;
    movingRows := zeros(size(residual, 1), 8);
    movingCount := 0;
    assert(activeRows >= 0 and activeRows <= size(residual, 1),
      "Active constraints exceed the line-search row capacity");
    for row in 1:size(residual, 1) loop
      if row > activeRows then
        break;
      end if;
      // A stationary residual contributes zero to the shifted cost and both
      // derivatives. Keep the order of the rows that affect the search.
      if direction[row] <> 0 then
        movingCount := movingCount + 1;
        inverse := 1 / regularization[row];
        weightedResidual := inverse * residual[row];
        movingRows[movingCount, :] := {residual[row], direction[row], inverse,
          regularization[row] * frictionLimit[row], frictionLimit[row],
          0.5 * residual[row] * weightedResidual, direction[row] * weightedResidual,
          0.5 * (direction[row] * inverse * direction[row])};
      end if;
    end for;
    start := evaluate(0, inertialSlope, inertialCurvature, movingRows, movingCount);
    current := evaluate(newton(start), inertialSlope, inertialCurvature, movingRows, movingCount);
    sampled := 2;
    if abs(current[slopeIndex]) < slopeTolerance and (current[alphaIndex] == 0 or current[costIndex] < 0) then
      alpha := current[alphaIndex];
      improvement := -current[costIndex];
      return;
    end if;

    orientation := if current[slopeIndex] < 0 then 1 else -1;
    previous := start;
    while current[slopeIndex] * orientation <= -slopeTolerance and sampled < evaluations loop
      proposal := newton(current);
      // A rounded step that stays at the same point would repeat this
      // evaluation until the cap and return the same point and cost.
      if proposal == current[alphaIndex] then
        alpha := current[alphaIndex];
        improvement := -current[costIndex];
        return;
      end if;
      previous := current;
      current := evaluate(proposal, inertialSlope, inertialCurvature, movingRows, movingCount);
      sampled := sampled + 1;
      if abs(current[slopeIndex]) < slopeTolerance and current[costIndex] < 0 then
        alpha := current[alphaIndex];
        improvement := -current[costIndex];
        return;
      end if;
    end while;
    if sampled >= evaluations then
      alpha := current[alphaIndex];
      improvement := -current[costIndex];
      return;
    end if;

    previousNewton := current;
    currentNewton := evaluate(newton(current), inertialSlope, inertialCurvature, movingRows, movingCount);
    sampled := sampled + 1;
    while sampled < evaluations loop
      candidates[1, :] := currentNewton;
      candidates[2, :] := previousNewton;
      candidates[3, :] := evaluate(0.5 * (current[alphaIndex] + previous[alphaIndex]),
        inertialSlope, inertialCurvature, movingRows, movingCount);
      sampled := sampled + 1;
      best := 0;
      for i in 1:3 loop
        if abs(candidates[i, slopeIndex]) < slopeTolerance then
          if best == 0 then
            best := i;
          elseif candidates[i, costIndex] < candidates[best, costIndex] then
            best := i;
          end if;
        end if;
      end for;
      if best > 0 then
        alpha := candidates[best, alphaIndex];
        improvement := -candidates[best, costIndex];
        return;
      end if;

      (current, movedCurrent) := tighten(current, candidates);
      (previous, movedPrevious) := tighten(previous, candidates);
      if movedCurrent then
        currentNewton := evaluate(newton(current), inertialSlope, inertialCurvature, movingRows, movingCount);
        sampled := sampled + 1;
      end if;
      if movedPrevious then
        previousNewton := evaluate(newton(previous), inertialSlope, inertialCurvature, movingRows, movingCount);
        sampled := sampled + 1;
      end if;
      if not (movedCurrent or movedPrevious) then
        alpha := candidates[3, alphaIndex];
        improvement := -candidates[3, costIndex];
        return;
      end if;
    end while;

    if current[costIndex] <= previous[costIndex] and current[costIndex] < 0 then
      alpha := current[alphaIndex];
      improvement := -current[costIndex];
    elseif previous[costIndex] < 0 then
      alpha := previous[alphaIndex];
      improvement := -previous[costIndex];
    else
      alpha := 0;
      improvement := 0;
    end if;
  end minimize;

protected
  constant Integer alphaIndex = 1;
  constant Integer costIndex = 2;
  constant Integer slopeIndex = 3;
  constant Integer curvatureIndex = 4;

  function newton
    input Real point[4];
    output Real alpha;
  algorithm
    alpha := point[alphaIndex] - point[slopeIndex] / point[curvatureIndex];
  end newton;

  function tighten
    input Real endpoint[4];
    input Real candidates[3, 4];
    output Real tightened[4];
    output Boolean moved;
  algorithm
    tightened := endpoint;
    moved := false;
    for i in 1:3 loop
      if (tightened[slopeIndex] < candidates[i, slopeIndex] and candidates[i, slopeIndex] < 0) or
         (tightened[slopeIndex] > candidates[i, slopeIndex] and candidates[i, slopeIndex] > 0) then
        tightened := candidates[i, :];
        moved := true;
      end if;
    end for;
  end tighten;

  function evaluate
    input Real alpha;
    input Real inertialSlope;
    input Real inertialCurvature;
    input Real movingRows[:, 8] "Residual, direction, inverse regularization, bound, limit, and quadratic coefficients";
    input Integer movingCount;
    output Real point[4];
  protected
    Real offset;
    Real linear;
    Real square;
    Real cost;
    Real slope;
    Real curvature;
    Real atPoint;
    Real startCost;
    Real residual;
    Real direction;
    Real inverse;
    Real bound;
    Real frictionLimit;
  algorithm
    offset := 0;
    linear := inertialSlope;
    square := 0.5 * inertialCurvature;
    cost := 0;
    slope := 0;
    curvature := 0;
    for row in 1:movingCount loop
      residual := movingRows[row, 1];
      direction := movingRows[row, 2];
      frictionLimit := movingRows[row, 5];
      atPoint := residual + alpha * direction;
      if frictionLimit > 0 then
        inverse := movingRows[row, 3];
        bound := movingRows[row, 4];
        cost := cost + frictionDifference(residual, atPoint, frictionLimit, bound, inverse);
        if abs(atPoint) < bound then
          slope := slope + inverse * atPoint * direction;
          curvature := curvature + inverse * direction * direction;
        elseif atPoint <= -bound then
          slope := slope - frictionLimit * direction;
        else
          slope := slope + frictionLimit * direction;
        end if;
      else
        startCost := if residual < 0 then movingRows[row, 6] else 0;
        if atPoint < 0 then
          offset := offset + (movingRows[row, 6] - startCost);
          linear := linear + movingRows[row, 7];
          square := square + movingRows[row, 8];
        else
          cost := cost - startCost;
        end if;
      end if;
    end for;
    point := {alpha, cost + (alpha * alpha * square + alpha * linear + offset),
      slope + (2 * alpha * square + linear), curvature + 2 * square};
    if point[curvatureIndex] <= 0 then
      point[curvatureIndex] := 1e-15;
    end if;
  end evaluate;

  function frictionDifference
    input Real start;
    input Real atPoint;
    input Real limit;
    input Real bound;
    input Real inverse;
    output Real difference;
  algorithm
    if abs(start) < bound and abs(atPoint) < bound then
      difference := 0.5 * inverse * (atPoint - start) * (atPoint + start);
    elseif start <= -bound and atPoint <= -bound then
      difference := limit * (start - atPoint);
    elseif start >= bound and atPoint >= bound then
      difference := limit * (atPoint - start);
    else
      difference := frictionCost(atPoint, limit, bound, inverse) - frictionCost(start, limit, bound, inverse);
    end if;
  end frictionDifference;

  function frictionCost
    input Real residual;
    input Real limit;
    input Real bound;
    input Real inverse;
    output Real cost;
  algorithm
    cost := if abs(residual) < bound then 0.5 * inverse * residual * residual
      else limit * (abs(residual) - 0.5 * bound);
  end frictionCost;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://Rumoca.Collision.PrimalLineSearch.minimize\">minimize</a> searches
along a supplied acceleration direction. Give the change in each row residual per unit
step and a positive regularization for each moving row. By default all rows
participate. For padded arrays, set <code>activeRows</code> to the length of the valid
prefix. The outputs are a step multiplier and the cost improvement.</p>
</html>"));
end PrimalLineSearch;
