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
    output Real alpha;
    output Real improvement;
  protected
    Real inverse[size(residual, 1)];
    Real bound[size(residual, 1)];
    Real quadratic[size(residual, 1), 3];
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
    Boolean movedCurrent;
    Boolean movedPrevious;
  algorithm
    alpha := 0;
    improvement := 0;
    inverse := 1 ./ regularization;
    bound := regularization .* frictionLimit;
    for row in 1:size(residual, 1) loop
      weightedResidual := inverse[row] * residual[row];
      quadratic[row, 1] := 0.5 * residual[row] * weightedResidual;
      quadratic[row, 2] := direction[row] * weightedResidual;
      quadratic[row, 3] := 0.5 * (direction[row] * inverse[row] * direction[row]);
    end for;
    start := evaluate(0, inertialSlope, inertialCurvature, residual, direction,
      inverse, bound, frictionLimit, quadratic);
    current := evaluate(newton(start), inertialSlope, inertialCurvature, residual, direction,
      inverse, bound, frictionLimit, quadratic);
    sampled := 2;
    if abs(current[slopeIndex]) < slopeTolerance and (current[alphaIndex] == 0 or current[costIndex] < 0) then
      alpha := current[alphaIndex];
      improvement := -current[costIndex];
      return;
    end if;

    orientation := if current[slopeIndex] < 0 then 1 else -1;
    previous := start;
    while current[slopeIndex] * orientation <= -slopeTolerance and sampled < evaluations loop
      previous := current;
      current := evaluate(newton(current), inertialSlope, inertialCurvature, residual, direction,
        inverse, bound, frictionLimit, quadratic);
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
    currentNewton := evaluate(newton(current), inertialSlope, inertialCurvature, residual, direction,
      inverse, bound, frictionLimit, quadratic);
    sampled := sampled + 1;
    while sampled < evaluations loop
      candidates[1, :] := currentNewton;
      candidates[2, :] := previousNewton;
      candidates[3, :] := evaluate(0.5 * (current[alphaIndex] + previous[alphaIndex]),
        inertialSlope, inertialCurvature, residual, direction, inverse, bound, frictionLimit, quadratic);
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
        currentNewton := evaluate(newton(current), inertialSlope, inertialCurvature, residual, direction,
          inverse, bound, frictionLimit, quadratic);
        sampled := sampled + 1;
      end if;
      if movedPrevious then
        previousNewton := evaluate(newton(previous), inertialSlope, inertialCurvature, residual, direction,
          inverse, bound, frictionLimit, quadratic);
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
    input Real residual[:];
    input Real direction[size(residual, 1)];
    input Real inverse[size(residual, 1)];
    input Real bound[size(residual, 1)];
    input Real frictionLimit[size(residual, 1)];
    input Real quadratic[size(residual, 1), 3];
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
  algorithm
    offset := 0;
    linear := inertialSlope;
    square := 0.5 * inertialCurvature;
    cost := 0;
    slope := 0;
    curvature := 0;
    for row in 1:size(residual, 1) loop
      atPoint := residual[row] + alpha * direction[row];
      if frictionLimit[row] > 0 then
        cost := cost + frictionDifference(residual[row], atPoint, frictionLimit[row], bound[row], inverse[row]);
        if abs(atPoint) < bound[row] then
          slope := slope + inverse[row] * atPoint * direction[row];
          curvature := curvature + inverse[row] * direction[row] * direction[row];
        elseif atPoint <= -bound[row] then
          slope := slope - frictionLimit[row] * direction[row];
        else
          slope := slope + frictionLimit[row] * direction[row];
        end if;
      else
        startCost := if residual[row] < 0 then quadratic[row, 1] else 0;
        if atPoint < 0 then
          offset := offset + (quadratic[row, 1] - startCost);
          linear := linear + quadratic[row, 2];
          square := square + quadratic[row, 3];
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
end PrimalLineSearch;
