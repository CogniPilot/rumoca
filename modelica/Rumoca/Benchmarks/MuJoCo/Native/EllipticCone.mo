// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package EllipticCone "Native scalar elliptic contact arithmetic"
  import Rumoca.Benchmarks.MuJoCo.ConstraintState;

  function region "Classify the scaled normal and tangent magnitude"
    input Real normal;
    input Real tangent;
    input Real mu;
    output Integer state;
  algorithm
    if tangent <= 0 then
      state := if normal < 0 then ConstraintState.Quadratic else ConstraintState.Satisfied;
    elseif normal >= mu*tangent then
      state := ConstraintState.Satisfied;
    elseif mu*normal + tangent <= 0 then
      state := ConstraintState.Quadratic;
    else
      state := ConstraintState.Cone;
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
    input Integer width = size(residual, 1) "Populated rows in the contact buffer";
    input Real costAtStart = 0;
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
      if axis >= width then
        break;
      end if;
      scaledTangent[axis] := residual[axis + 1]*friction[axis];
    end for;
    magnitude := sqrt(BLAS.dot(scaledTangent, scaledTangent, width - 1));
    state := if width == 1 then
      (if residual[1] < 0 then ConstraintState.Quadratic else ConstraintState.Satisfied)
      else region(normal, magnitude, mu);
    force := zeros(size(residual, 1));
    cost := costAtStart;
    if state == ConstraintState.Quadratic then
      for row in 1:size(residual, 1) loop
        if row > width then
          break;
        end if;
        force[row] := (-inverseRegularization[row])*residual[row];
        cost := cost + 0.5*inverseRegularization[row]*residual[row]*residual[row];
      end for;
    elseif state == ConstraintState.Cone then
      coefficient := coneWeight(inverseRegularization[1], mu);
      distance := normal - mu*magnitude;
      cost := cost + 0.5*coefficient*distance*distance;
      force[1] := -coefficient*distance*mu;
      for tangent in 1:size(residual, 1) - 1 loop
        if tangent >= width then
          break;
        end if;
        force[tangent + 1] := (-force[1])*(scaledTangent[tangent]/magnitude)*friction[tangent];
      end for;
    end if;
  end update;

  function factor "Factor the Hessian of one contact in the cone region"
    input Real residual[:];
    input Real friction[max(1, size(residual, 1) - 1)];
    input Real mu, normalWeight;
    input Integer width = size(residual, 1);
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
      if axis >= width then
        break;
      end if;
      tangent[axis] := residual[axis + 1]*friction[axis];
    end for;
    magnitude := sqrt(BLAS.dot(tangent, tangent, width - 1));
    coefficient := coneWeight(normalWeight, mu);
    factorRows := zeros(size(friction, 1), size(residual, 1));
    rank := 0;
    if magnitude > 0 and coefficient > 0 then
      rootWeight := sqrt(coefficient);
      tangent := tangent/magnitude;
      normalWeightRoot := rootWeight*mu;
      factorRows[1, 1] := normalWeightRoot;
      for axis in 1:size(residual, 1) - 1 loop
        if axis >= width then
          break;
        end if;
        factorRows[1, axis + 1] := (-normalWeightRoot)*tangent[axis]*friction[axis];
      end for;
      rank := 1;
      tangentialCurvature := mu*mu - mu*(normal/magnitude);
      if tangentialCurvature > 0 then
        rank := width - 1;
        tangentWeightRoot := rootWeight*sqrt(tangentialCurvature);
        inverseNorm := 0;
        if width <> 3 then
          tangent[1] := tangent[1] + (if tangent[1] >= 0 then 1 else -1);
          inverseNorm := 2/BLAS.dot(tangent, tangent, width - 1);
        end if;
        for row in 2:size(residual, 1) - 1 loop
          if row >= width then
            break;
          end if;
          if width == 3 then
            factorRows[row, 2] := (-tangentWeightRoot)*tangent[2]*friction[1];
            factorRows[row, 3] := tangentWeightRoot*tangent[1]*friction[2];
          else
            scale := inverseNorm*tangent[row];
            for axis in 1:size(residual, 1) - 1 loop
              if axis >= width then
                break;
              end if;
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
    input Integer width = size(jacobian, 1);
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
            if axis > width then
              break;
            end if;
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
    input Integer width = size(residual, 1);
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
      if axis >= width then
        break;
      end if;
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
    input Boolean batch3 = false "Use the three-row batch's product grouping";
    output Real cost;
  protected
    Real magnitudeChange;
    Real distanceChange;
    Real distance;
    Real boundary;
    Real deltaQuadratic;
  algorithm
    deltaQuadratic := if batch3 then alpha*(alpha*quadratic[3] + quadratic[2])
      else alpha*alpha*quadratic[3] + alpha*quadratic[2];
    if initialState == ConstraintState.Satisfied then
      if trialState == ConstraintState.Quadratic then
        cost := deltaQuadratic + quadratic[1];
      elseif trialState == ConstraintState.Cone then
        distance := trialNormal - mu*trialMagnitude;
        cost := halfWeightedSquare(coefficient, distance, batch3);
      else
        cost := 0;
      end if;
    elseif initialState == ConstraintState.Quadratic then
      if trialState == ConstraintState.Quadratic then
        cost := deltaQuadratic;
      elseif trialState == ConstraintState.Cone then
        boundary := mu*trialNormal + trialMagnitude;
        cost := alpha*(alpha*quadratic[3] + quadratic[2]) - halfWeightedSquare(coefficient, boundary, batch3);
      else
        cost := -quadratic[1];
      end if;
    elseif trialState == ConstraintState.Cone then
      magnitudeChange := squaredMagnitudeChange/(trialMagnitude + magnitude);
      distanceChange := alpha*normalVelocity - mu*magnitudeChange;
      distance := normal - mu*magnitude;
      cost := if batch3 then 0.5*(coefficient*(distanceChange*(2*distance + distanceChange)))
        else 0.5*coefficient*distanceChange*(2*distance + distanceChange);
    elseif trialState == ConstraintState.Quadratic then
      boundary := mu*normal + magnitude;
      cost := alpha*(alpha*quadratic[3] + quadratic[2]) + halfWeightedSquare(coefficient, boundary, batch3);
    else
      distance := normal - mu*magnitude;
      cost := -halfWeightedSquare(coefficient, distance, batch3);
    end if;
  end shiftedCost;

  function halfWeightedSquare "Apply the scalar or three-row-batch multiplication order"
    input Real weight, value;
    input Boolean batch3;
    output Real cost;
  algorithm
    cost := if batch3 then 0.5*(weight*(value*value)) else 0.5*weight*value*value;
  end halfWeightedSquare;

  function evaluateDirection "Evaluate the primary line-search objective and its two derivatives"
    input Real alpha, quadratic[3];
    input Real normal, normalVelocity, magnitude, coefficient, mu;
    input Real tangent[:], tangentVelocity[size(tangent, 1)];
    input Integer tangentCount = size(tangent, 1);
    input Boolean batch3 = false;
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
    Real inverseMagnitude, tangentSlope, normalRatio, distance;
    Integer state;
  algorithm
    trialNormal := normal + alpha*normalVelocity;
    squaredMagnitude := 0;
    squaredMagnitudeChange := 0;
    tangentProduct := 0;
    trialTangent := zeros(size(tangent, 1));
    for axis in 1:size(tangent, 1) loop
      if axis > tangentCount then
        break;
      end if;
      trialTangent[axis] := tangent[axis] + alpha*tangentVelocity[axis];
      squaredMagnitude := squaredMagnitude + trialTangent[axis]*trialTangent[axis];
      tangentProduct := tangentProduct + trialTangent[axis]*tangentVelocity[axis];
      squaredMagnitudeChange := squaredMagnitudeChange
        + alpha*tangentVelocity[axis]*(tangent[axis] + trialTangent[axis]);
    end for;
    trialMagnitude := sqrt(squaredMagnitude);
    state := region(trialNormal, trialMagnitude, mu);
    cost := 0 + shiftedCost(alpha, quadratic, normal, normalVelocity, magnitude, coefficient, mu,
      trialNormal, trialMagnitude, squaredMagnitudeChange, region(normal, magnitude, mu), state, batch3);
    slope := 0;
    curvature := 0;
    if state == ConstraintState.Quadratic then
      slope := slope + (2*alpha*quadratic[3] + quadratic[2]);
      curvature := curvature + 2*quadratic[3];
    elseif state == ConstraintState.Cone then
      if batch3 then
        inverseMagnitude := 1/trialMagnitude;
        unitTangent := trialTangent*inverseMagnitude;
        tangentSlope := tangentProduct*inverseMagnitude;
        normalRatio := trialNormal*inverseMagnitude;
      else
        unitTangent := trialTangent/trialMagnitude;
        tangentSlope := tangentProduct/trialMagnitude;
        normalRatio := trialNormal/trialMagnitude;
      end if;
      squaredCross := 0;
      for first in 1:size(tangent, 1) loop
        if first > tangentCount then
          break;
        end if;
        for second in first + 1:size(tangent, 1) loop
          if second > tangentCount then
            break;
          end if;
          crossComponent := unitTangent[first]*tangentVelocity[second] - unitTangent[second]*tangentVelocity[first];
          squaredCross := squaredCross + crossComponent*crossComponent;
        end for;
      end for;
      distanceSlope := normalVelocity - mu*tangentSlope;
      distance := trialNormal - mu*trialMagnitude;
      slope := slope + (if batch3 then coefficient*(distance*distanceSlope) else coefficient*distance*distanceSlope);
      curvature := curvature + coefficient*(distanceSlope*distanceSlope
        + (normalRatio - mu)*(-mu*squaredCross));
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
