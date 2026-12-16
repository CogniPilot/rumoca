// SPDX-License-Identifier: Apache-2.0
// Derived from MuJoCo Warp 4.1.0, Copyright 2025 The Newton Developers.
within Rumoca.Benchmarks.MuJoCo.Warp;
package EllipticCone "Elliptic contact forces and weighted Hessian rows in Warp order"
  import Rumoca.MathUtilities.fusedMultiplyAdd;
  import Rumoca.Benchmarks.MuJoCo.Native.Primal;

  function evaluate "Evaluate the force, region, and virtual Hessian data for one contact"
    input Real residual[6] "Constraint acceleration minus reference, with normal first";
    input Real inverseRegularization[6];
    input Real friction[5] "Friction coefficients in tangent order";
    input Real muScale "Reciprocal square root of the impedance ratio";
    input Integer dimension "Number of active contact rows, 3, 4, or 6";
    output Real force[6];
    output Integer state[6];
    output Real coefficients[6, 6] "Coefficients of each virtual row over the original contact rows";
    output Real weight[6] "Hessian weight of each virtual row in the cone region";
  protected
    Real mu, normal, tangent, tangentSquared, u[6], delta, dm;
  algorithm
    assert(dimension == 3 or dimension == 4 or dimension == 6, "Unsupported elliptic contact dimension");
    force := zeros(6);
    state := fill(Primal.Satisfied, 6);
    coefficients := zeros(6, 6);
    weight := zeros(6);
    u := zeros(6);
    tangentSquared := 0;
    mu := friction[1]*muScale;
    normal := residual[1]*mu;
    for row in 2:6 loop
      if row > dimension then
        break;
      end if;
      u[row] := residual[row]*friction[row - 1];
      tangentSquared := fusedMultiplyAdd(u[row], u[row], tangentSquared);
    end for;
    tangent := if tangentSquared <= 0 then 0 else sqrt(tangentSquared);
    if normal >= mu*tangent or (tangent <= 0 and normal >= 0) then
      return;
    elseif fusedMultiplyAdd(mu, normal, tangent) <= 0 or (tangent <= 0 and normal < 0) then
      for row in 1:6 loop
        if row > dimension then
          break;
        end if;
        force[row] := (-inverseRegularization[row])*residual[row];
        state[row] := Primal.Quadratic;
      end for;
    else
      dm := middleWeight(inverseRegularization[1], mu*mu);
      delta := normal - mu*tangent;
      force[1] := (-dm)*delta*mu;
      for row in 1:6 loop
        if row > dimension then
          break;
        end if;
        state[row] := Primal.Cone;
        if row > 1 then
          force[row] := (-safeDivide(force[1], tangent))*(u[row]*friction[row - 1]);
        end if;
      end for;
      (coefficients, weight) := virtualRows(dimension, mu, dm, residual[1], u, tangentSquared, friction);
    end if;
  end evaluate;

  function hessianRows "Build the effective Jacobian and weights for dense Newton"
    input Real jacobian[6, :];
    input Real inverseRegularization[6];
    input Integer state[6];
    input Real coefficients[6, 6], coneWeight[6];
    input Integer dimension;
    output Real effectiveJacobian[6, size(jacobian, 2)], weights[6];
  protected
    Real value;
  algorithm
    effectiveJacobian := jacobian;
    weights := zeros(6);
    for row in 1:6 loop
      if row > dimension then
        break;
      end if;
      if state[row] == Primal.Quadratic then
        weights[row] := inverseRegularization[row];
      elseif state[row] == Primal.Cone then
        weights[row] := coneWeight[row];
        for axis in 1:size(jacobian, 2) loop
          value := 0;
          for coordinate in 1:6 loop
            if coefficients[row, coordinate] <> 0 then
              value := fusedMultiplyAdd(coefficients[row, coordinate], jacobian[coordinate, axis], value);
            end if;
          end for;
          effectiveJacobian[row, axis] := value;
        end for;
      end if;
    end for;
  end hessianRows;

protected
  constant Real minimum = 1e-15;

  function middleWeight "Compute the regularized cone curvature scale"
    input Real normalWeight, muSquared;
    output Real weight;
  algorithm
    weight := safeDivide(normalWeight, muSquared*(1 + muSquared));
  end middleWeight;

  function safeDivide "Use the reference denominator for a zero divisor"
    input Real numerator, denominator;
    output Real quotient;
  algorithm
    quotient := numerator/(if denominator <> 0 then denominator else minimum);
  end safeDivide;

  function sumSquares "Accumulate the Warp vector dot product in coordinate order"
    input Real x[6];
    output Real squared;
  algorithm
    squared := 0;
    for i in 1:6 loop
      squared := fusedMultiplyAdd(x[i], x[i], squared);
    end for;
  end sumSquares;

  function virtualRows "Form the weighted rows of the cone curvature factorization"
    input Integer dimension;
    input Real mu, dm, normalResidual, u[6], tangentSquared, friction[5];
    output Real coefficients[6, 6], weight[6];
  protected
    Integer column;
    Real inverseTangent, unit[6], unitSquared, radius, reflector[6], reflectorSquared, scale, curvature, h;
  algorithm
    coefficients := zeros(6, 6);
    weight := zeros(6);
    if dm == 0 then
      return;
    end if;

    inverseTangent := safeDivide(1, max(sqrt(tangentSquared), minimum));
    unit := u*inverseTangent;
    coefficients[1, 1] := mu;
    weight[1] := dm;
    for axis in 2:6 loop
      if axis > dimension then
        break;
      end if;
      coefficients[1, axis] := (-mu)*unit[axis]*friction[axis - 1];
    end for;

    unitSquared := sumSquares(unit);
    curvature := (mu*mu)*fusedMultiplyAdd(-normalResidual, inverseTangent, 1);
    radius := sqrt(unitSquared);
    reflector := if radius > 0 then unit*(1/radius) else {0, 1, 0, 0, 0, 0};
    reflector[2] := reflector[2] + (if reflector[2] >= 0 then 1 else -1);
    reflectorSquared := sumSquares(reflector);
    for row in 2:6 loop
      if row > dimension then
        break;
      end if;
      column := if row == dimension then 2 else row + 1;
      weight[row] := if row == dimension then dm*curvature*(1 - unitSquared) else dm*curvature;
      scale := (-2)*reflector[column]/reflectorSquared;
      for axis in 2:6 loop
        if axis > dimension then
          break;
        end if;
        h := scale*reflector[axis];
        if axis == column then
          h := h + 1;
        end if;
        coefficients[row, axis] := h*friction[axis - 1];
      end for;
    end for;
  end virtualRows;

  annotation(Documentation(info = "<html>
<p>Replays the elliptic contact force update and virtual Hessian rows of
<a href=\"https://github.com/google-deepmind/mujoco_warp/blob/v4.1.0/mujoco_warp/_src/solver.py\">MuJoCo Warp 4.1.0</a>.
The virtual rows use a Householder reflector in tangent space. Their
weights apply when the contact is in the cone region. The force and
coefficient arrays use the normal row first, followed by the active
tangent rows, with zero padding through dimension six.</p>
</html>"));
end EllipticCone;
