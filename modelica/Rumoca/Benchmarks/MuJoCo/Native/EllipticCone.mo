// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package EllipticCone "Native scalar elliptic contact arithmetic"
  function region "Classify the scaled normal and tangent magnitude"
    input Real normal;
    input Real tangent;
    input Real mu;
    output Integer state;
  algorithm
    if tangent <= 0 then
      state := if normal < 0 then Primal.Quadratic else Primal.Satisfied;
    elseif normal >= mu*tangent then
      state := Primal.Satisfied;
    elseif mu*normal + tangent <= 0 then
      state := Primal.Quadratic;
    else
      state := Primal.Cone;
    end if;
  end region;

  function coneWeight "Compute the surface cost coefficient"
    input Real normalWeight;
    input Real mu;
    output Real coefficient;
  protected
    Real squaredMu;
  algorithm
    squaredMu := mu*mu;
    coefficient := normalWeight/(squaredMu*(1 + squaredMu));
  end coneWeight;

  function update "Evaluate force and cost for one elliptic contact"
    input Real residual[:];
    input Real inverseRegularization[size(residual, 1)];
    input Real friction[max(1, size(residual, 1) - 1)];
    input Real mu;
    output Real force[size(residual, 1)];
    output Integer state;
    output Real cost;
  protected
    Real normal;
    Real scaledTangent[size(friction, 1)];
    Real magnitude;
    Real distance;
    Real coefficient;
  algorithm
    normal := residual[1]*mu;
    scaledTangent := zeros(size(friction, 1));
    for axis in 1:size(residual, 1) - 1 loop
      scaledTangent[axis] := residual[axis + 1]*friction[axis];
    end for;
    magnitude := sqrt(BLAS.dot(scaledTangent, scaledTangent));
    state := if size(residual, 1) == 1 then
      (if residual[1] < 0 then Primal.Quadratic else Primal.Satisfied)
      else region(normal, magnitude, mu);
    force := zeros(size(residual, 1));
    cost := 0;
    if state == Primal.Quadratic then
      for row in 1:size(residual, 1) loop
        force[row] := (-inverseRegularization[row])*residual[row];
        cost := cost + 0.5*inverseRegularization[row]*residual[row]*residual[row];
      end for;
    elseif state == Primal.Cone then
      coefficient := coneWeight(inverseRegularization[1], mu);
      distance := normal - mu*magnitude;
      cost := cost + 0.5*coefficient*distance*distance;
      force[1] := -coefficient*distance*mu;
      for tangent in 1:size(residual, 1) - 1 loop
        force[tangent + 1] := (-force[1])*(scaledTangent[tangent]/magnitude)*friction[tangent];
      end for;
    end if;
  end update;

  function factor "Factor the Hessian of one contact in the cone region"
    input Real residual[:];
    input Real friction[max(1, size(residual, 1) - 1)];
    input Real mu, normalWeight;
    output Real factorRows[size(friction, 1), size(residual, 1)];
    output Integer rank;
  protected
    Real normal;
    Real tangent[size(friction, 1)];
    Real magnitude;
    Real coefficient;
    Real rootWeight;
    Real normalWeightRoot;
    Real tangentWeightRoot;
    Real tangentialCurvature;
    Real inverseNorm;
    Real scale;
  algorithm
    normal := residual[1]*mu;
    tangent := zeros(size(friction, 1));
    for axis in 1:size(residual, 1) - 1 loop
      tangent[axis] := residual[axis + 1]*friction[axis];
    end for;
    magnitude := sqrt(BLAS.dot(tangent, tangent));
    coefficient := coneWeight(normalWeight, mu);
    factorRows := zeros(size(friction, 1), size(residual, 1));
    rank := 0;
    if magnitude > 0 and coefficient > 0 then
      rootWeight := sqrt(coefficient);
      tangent := tangent/magnitude;
      normalWeightRoot := rootWeight*mu;
      factorRows[1, 1] := normalWeightRoot;
      for axis in 1:size(residual, 1) - 1 loop
        factorRows[1, axis + 1] := (-normalWeightRoot)*tangent[axis]*friction[axis];
      end for;
      rank := 1;
      tangentialCurvature := mu*mu - mu*(normal/magnitude);
      if tangentialCurvature > 0 then
        rank := size(friction, 1);
        tangentWeightRoot := rootWeight*sqrt(tangentialCurvature);
        inverseNorm := 0;
        if size(friction, 1) <> 2 then
          tangent[1] := tangent[1] + (if tangent[1] >= 0 then 1 else -1);
          inverseNorm := 2/BLAS.dot(tangent, tangent);
        end if;
        for row in 2:size(residual, 1) - 1 loop
          if size(friction, 1) == 2 then
            for axis in 1:size(residual, 1) - 1 loop
              scale := if axis == 1 then -tangentWeightRoot else tangentWeightRoot;
              factorRows[row, axis + 1] := scale*tangent[size(friction, 1) + 1 - axis]*friction[axis];
            end for;
          else
            scale := inverseNorm*tangent[row];
            for axis in 1:size(residual, 1) - 1 loop
              factorRows[row, axis + 1] := tangentWeightRoot
                *((if axis == row then 1 else 0) - scale*tangent[axis])*friction[axis];
            end for;
          end if;
        end for;
      end if;
    end if;
  end factor;

  function projectFactor "Project the cone Hessian factor into generalized coordinates"
    input Real factorRows[:, :];
    input Integer rank;
    input Real jacobian[size(factorRows, 2), :];
    output Real projected[size(factorRows, 1), size(jacobian, 2)];
  protected
    Integer first;
    Real accumulated;
  algorithm
    projected := zeros(size(factorRows, 1), size(jacobian, 2));
    for row in 1:size(factorRows, 1) loop
      if row <= rank then
        first := if row == 1 then 1 else 2;
        for column in 1:size(jacobian, 2) loop
          accumulated := factorRows[row, first]*jacobian[first, column];
          for axis in 2:size(jacobian, 1) loop
            if axis > first then
              accumulated := accumulated + factorRows[row, axis]*jacobian[axis, column];
            end if;
          end for;
          projected[row, column] := accumulated;
        end for;
      end if;
    end for;
  end projectFactor;

  function prepareDirection "Prepare the native quadratic and cone coordinates for a line"
    input Real residual[:];
    input Real direction[size(residual, 1)];
    input Real inverseRegularization[size(residual, 1)];
    input Real friction[max(1, size(residual, 1) - 1)];
    input Real mu;
    output Real quadratic[3] "Constant, linear and quadratic coefficients in alpha";
    output Real normal, normalVelocity, magnitude, coefficient;
    output Real tangent[size(friction, 1)], tangentVelocity[size(friction, 1)];
  protected
    Real weightedResidual;
    Real squaredMagnitude;
  algorithm
    weightedResidual := inverseRegularization[1]*residual[1];
    quadratic := {residual[1]*weightedResidual, direction[1]*weightedResidual,
      direction[1]*inverseRegularization[1]*direction[1]};
    squaredMagnitude := 0;
    tangent := zeros(size(friction, 1));
    tangentVelocity := zeros(size(friction, 1));
    for axis in 1:size(residual, 1) - 1 loop
      weightedResidual := inverseRegularization[axis + 1]*residual[axis + 1];
      quadratic[1] := quadratic[1] + residual[axis + 1]*weightedResidual;
      quadratic[2] := quadratic[2] + direction[axis + 1]*weightedResidual;
      quadratic[3] := quadratic[3] + direction[axis + 1]*inverseRegularization[axis + 1]*direction[axis + 1];
      tangent[axis] := residual[axis + 1]*friction[axis];
      tangentVelocity[axis] := direction[axis + 1]*friction[axis];
      squaredMagnitude := squaredMagnitude + tangent[axis]*tangent[axis];
    end for;
    quadratic[1] := quadratic[1]*0.5;
    quadratic[3] := quadratic[3]*0.5;
    normal := residual[1]*mu;
    normalVelocity := direction[1]*mu;
    magnitude := sqrt(squaredMagnitude);
    coefficient := coneWeight(inverseRegularization[1], mu);
  end prepareDirection;

  function shiftedCost "Evaluate the native cone cost change across two regions"
    input Real alpha, quadratic[3];
    input Real normal, normalVelocity, magnitude, coefficient, mu;
    input Real trialNormal, trialMagnitude, squaredMagnitudeChange;
    input Integer initialState, trialState;
    output Real cost;
  protected
    Real magnitudeChange;
    Real distanceChange;
    Real distance;
    Real boundary;
  algorithm
    if initialState == Primal.Satisfied then
      if trialState == Primal.Quadratic then
        cost := alpha*alpha*quadratic[3] + alpha*quadratic[2] + quadratic[1];
      elseif trialState == Primal.Cone then
        distance := trialNormal - mu*trialMagnitude;
        cost := 0.5*coefficient*distance*distance;
      else
        cost := 0;
      end if;
    elseif initialState == Primal.Quadratic then
      if trialState == Primal.Quadratic then
        cost := alpha*alpha*quadratic[3] + alpha*quadratic[2];
      elseif trialState == Primal.Cone then
        boundary := mu*trialNormal + trialMagnitude;
        cost := alpha*(alpha*quadratic[3] + quadratic[2]) - 0.5*coefficient*boundary*boundary;
      else
        cost := -quadratic[1];
      end if;
    elseif trialState == Primal.Cone then
      magnitudeChange := squaredMagnitudeChange/(trialMagnitude + magnitude);
      distanceChange := alpha*normalVelocity - mu*magnitudeChange;
      distance := normal - mu*magnitude;
      cost := 0.5*coefficient*distanceChange*(2*distance + distanceChange);
    elseif trialState == Primal.Quadratic then
      boundary := mu*normal + magnitude;
      cost := alpha*(alpha*quadratic[3] + quadratic[2]) + 0.5*coefficient*boundary*boundary;
    else
      distance := normal - mu*magnitude;
      cost := -0.5*coefficient*distance*distance;
    end if;
  end shiftedCost;

  function evaluateDirection "Evaluate the primary line-search objective and its two derivatives"
    input Real alpha, quadratic[3];
    input Real normal, normalVelocity, magnitude, coefficient, mu;
    input Real tangent[:], tangentVelocity[size(tangent, 1)];
    output Real cost, slope, curvature;
  protected
    Real trialNormal;
    Real trialTangent[size(tangent, 1)];
    Real trialMagnitude;
    Real squaredMagnitude;
    Real squaredMagnitudeChange;
    Real tangentProduct;
    Real unitTangent[size(tangent, 1)];
    Real crossComponent;
    Real squaredCross;
    Real distanceSlope;
    Integer state;
  algorithm
    trialNormal := normal + alpha*normalVelocity;
    squaredMagnitude := 0;
    squaredMagnitudeChange := 0;
    tangentProduct := 0;
    for axis in 1:size(tangent, 1) loop
      trialTangent[axis] := tangent[axis] + alpha*tangentVelocity[axis];
      squaredMagnitude := squaredMagnitude + trialTangent[axis]*trialTangent[axis];
      tangentProduct := tangentProduct + trialTangent[axis]*tangentVelocity[axis];
      squaredMagnitudeChange := squaredMagnitudeChange
        + alpha*tangentVelocity[axis]*(tangent[axis] + trialTangent[axis]);
    end for;
    trialMagnitude := sqrt(squaredMagnitude);
    state := region(trialNormal, trialMagnitude, mu);
    cost := 0 + shiftedCost(alpha, quadratic, normal, normalVelocity, magnitude, coefficient, mu,
      trialNormal, trialMagnitude, squaredMagnitudeChange, region(normal, magnitude, mu), state);
    slope := 0;
    curvature := 0;
    if state == Primal.Quadratic then
      slope := slope + (2*alpha*quadratic[3] + quadratic[2]);
      curvature := curvature + 2*quadratic[3];
    elseif state == Primal.Cone then
      unitTangent := trialTangent/trialMagnitude;
      squaredCross := 0;
      for first in 1:size(tangent, 1) loop
        for second in first + 1:size(tangent, 1) loop
          crossComponent := unitTangent[first]*tangentVelocity[second] - unitTangent[second]*tangentVelocity[first];
          squaredCross := squaredCross + crossComponent*crossComponent;
        end for;
      end for;
      distanceSlope := normalVelocity - mu*(tangentProduct/trialMagnitude);
      slope := slope + coefficient*(trialNormal - mu*trialMagnitude)*distanceSlope;
      curvature := curvature + coefficient*(distanceSlope*distanceSlope
        + (trialNormal/trialMagnitude - mu)*(-mu*squaredCross));
    end if;
  end evaluateDirection;

  annotation(Documentation(info = "<html>
<p>Evaluates one elliptic contact in the native scalar constraint and
line-search paths and provides its low-rank Hessian contribution.
The constraint update uses the native norm reduction.
The line search accumulates the squared norm in contact-axis order and
computes the shifted objective directly, including across region changes.</p>
<p>Follows
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_core_constraint.c\">MuJoCo 4.1.0 constraint update</a>
and its
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_solver.c\">primal line search</a>.</p>
</html>"));
end EllipticCone;
