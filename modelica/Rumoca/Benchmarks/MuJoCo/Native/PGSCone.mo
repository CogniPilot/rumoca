// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package PGSCone "Native dense PGS updates for elliptic contact blocks"
  import Rumoca.Benchmarks.MuJoCo.ConstraintState;

  constant Real minimum = 1e-15 "Native normal force and ray denominator floor";

  function project "Project an extrapolated force block onto its feasible ellipsoid"
    input Real force[6];
    input Real friction[5];
    input Integer dimension;
    output Real projected[6];
  algorithm
    projected := zeros(6);
    if not (force[1] < 0) then
      projected[1] := force[1];
      projected[2:6] := projectTangent(force[2:6], force[1], friction, dimension - 1, true);
    end if;
  end project;

  function classify "Classify an elliptic block from its dual force"
    input Real force[6];
    input Real friction[5], mu;
    input Integer dimension;
    output Integer state;
  protected
    Real normal, tangent[5], magnitude;
  algorithm
    normal := force[1]/mu;
    tangent := zeros(5);
    for axis in 1:5 loop
      if axis >= dimension then
        break;
      end if;
      tangent[axis] := force[axis + 1]/friction[axis];
    end for;
    magnitude := sqrt(if dimension == 4 then BLAS.dot3(tangent[1:3], tangent[1:3])
      else BLAS.dot(tangent, tangent, dimension - 1));
    state := if mu*normal >= magnitude then ConstraintState.Satisfied
      else if normal + mu*magnitude <= 0 then ConstraintState.Quadratic else ConstraintState.Cone;
  end classify;

  function warmForce "Evaluate the carried acceleration against an elliptic block"
    input Real residual[6], inverseRegularization[6];
    input Real friction[5], mu;
    input Integer dimension;
    output Real force[6];
  algorithm
    force := zeros(6);
    if dimension == 3 then
      force[1:3] := EllipticCone.update(residual[1:3], inverseRegularization[1:3], friction[1:2], mu);
    elseif dimension == 4 then
      force[1:4] := EllipticCone.update(residual[1:4], inverseRegularization[1:4], friction[1:3], mu);
    else
      force := EllipticCone.update(residual, inverseRegularization, friction, mu);
    end if;
  end warmForce;

  function update "Update the normal ray and tangent force of an elliptic block"
    input Real A[6, 6], residual[6], previous[6], inverseDiagonal;
    input Real friction[5];
    input Integer dimension;
    output Real force[6];
    output Real improvement;
  protected
    Real tangentForce[5], delta[6];
    Real change, quadratic;
  algorithm
    force := normalUpdate(A, residual, previous, inverseDiagonal, dimension);
    if not (force[1] < minimum) then
      tangentForce := updateTangent(A, residual, previous, friction, force[1], dimension);
      force[2:6] := tangentForce;
    else
      force[2:6] := zeros(5);
    end if;

    delta := force - previous;
    quadratic := 0;
    for row in 1:6 loop
      if row > dimension then
        break;
      end if;
      quadratic := quadratic + delta[row]*blockDot(A[row, :], delta, dimension);
    end for;
    change := 0.5*quadratic + blockDot(delta, residual, dimension);
    if change > 1e-10 then
      force := previous;
      improvement := -0.0;
    else
      improvement := -change;
    end if;
  end update;

protected
  function blockDot "Use the native fixed three-coordinate or general reduction"
    input Real a[6], b[6];
    input Integer dimension;
    output Real value;
  algorithm
    value := if dimension == 3 then BLAS.dot3(a[1:3], b[1:3]) else BLAS.dot(a, b, dimension);
  end blockDot;

  function normalUpdate "Update the normal force or rescale the existing force ray"
    input Real A[6, 6], residual[6], previous[6], inverseDiagonal;
    input Integer dimension;
    output Real force[6];
  protected
    Real product[6], denominator, step;
  algorithm
    force := previous;
    if previous[1] < minimum then
      force := zeros(6);
      force[1] := previous[1] - residual[1]*inverseDiagonal;
      if force[1] < 0 then
        force[1] := 0;
      end if;
    else
      product := zeros(6);
      for row in 1:6 loop
        if row > dimension then
          break;
        end if;
        product[row] := blockDot(A[row, :], previous, dimension);
      end for;
      denominator := blockDot(previous, product, dimension);
      if denominator >= minimum then
        step := -blockDot(previous, residual, dimension)/denominator;
        if previous[1] + step*previous[1] < 0 then
          step := -1;
        end if;
        for axis in 1:6 loop
          if axis > dimension then
            break;
          end if;
          force[axis] := previous[axis] + step*previous[axis];
        end for;
      end if;
    end if;
  end normalUpdate;

  function updateTangent "Solve the tangent trust-region problem at the accepted normal force"
    input Real A[6, 6], residual[6], previous[6], friction[5], normal;
    input Integer dimension;
    output Real force[5];
  protected
    Real tangentMatrix[5, 5], tangentResidual[5], oldTangent[5];
    Real normalChange, product;
    Boolean constrained;
  algorithm
    tangentMatrix := A[2:6, 2:6];
    oldTangent := previous[2:6];
    normalChange := normal - previous[1];
    tangentResidual := zeros(5);
    for row in 1:5 loop
      if row >= dimension then
        break;
      end if;
      product := if dimension == 3 then
          tangentMatrix[row, 1]*oldTangent[1] + tangentMatrix[row, 2]*oldTangent[2]
        else if dimension == 4 then BLAS.dot3(tangentMatrix[row, 1:3], oldTangent[1:3])
        else BLAS.dot(tangentMatrix[row, :], oldTangent);
      tangentResidual[row] := (residual[row + 1] - product) + A[row + 1, 1]*normalChange;
    end for;
    force := zeros(5);
    if dimension == 3 then
      (force[1:2], constrained) := solve2(tangentMatrix[1:2, 1:2], tangentResidual[1:2], friction[1:2], normal);
    elseif dimension == 4 then
      (force[1:3], constrained) := solve3(tangentMatrix[1:3, 1:3], tangentResidual[1:3], friction[1:3], normal);
    else
      (force, constrained) := solve5(tangentMatrix, tangentResidual, friction, normal);
    end if;
    if constrained then
      force := projectTangent(force, normal, friction, dimension - 1, false);
    end if;
  end updateTangent;

  function projectTangent "Scale a tangent force to the ellipsoid when required"
    input Real force[5], normal, friction[5];
    input Integer tangents;
    input Boolean feasibleOnly;
    output Real projected[5];
  protected
    Real squaredNorm, squaredNormal, scale;
  algorithm
    projected := force;
    squaredNorm := 0;
    for axis in 1:5 loop
      if axis > tangents then
        break;
      end if;
      squaredNorm := squaredNorm + force[axis]*force[axis]/(friction[axis]*friction[axis]);
    end for;
    squaredNormal := normal*normal;
    if not feasibleOnly or squaredNorm > squaredNormal then
      scale := sqrt(squaredNormal/max(minimum, squaredNorm));
      for axis in 1:5 loop
        if axis > tangents then
          break;
        end if;
        projected[axis] := force[axis]*scale;
      end for;
    end if;
  end projectTangent;

  function solve2 "Solve the native two-variable tangent QCQP"
    input Real A[2, 2], b[2], scale[2], radius;
    output Real force[2];
    output Boolean constrained;
  protected
    Real a11, a22, a12, b1, b2, det, inv, p11, p22, p12;
    Real v1 = 0, v2 = 0, lambda = 0, value, derivative, delta;
  algorithm
    force := zeros(2);
    constrained := false;
    b1 := b[1]*scale[1];
    b2 := b[2]*scale[2];
    a11 := A[1, 1]*scale[1]*scale[1];
    a22 := A[2, 2]*scale[2]*scale[2];
    a12 := A[1, 2]*scale[1]*scale[2];
    for iteration in 1:20 loop
      det := (a11 + lambda)*(a22 + lambda) - a12*a12;
      if det < 1e-10 then
        return;
      end if;
      inv := 1/det;
      p11 := (a22 + lambda)*inv;
      p22 := (a11 + lambda)*inv;
      p12 := -a12*inv;
      v1 := -p11*b1 - p12*b2;
      v2 := -p12*b1 - p22*b2;
      value := v1*v1 + v2*v2 - radius*radius;
      if value < 1e-10 then
        break;
      end if;
      derivative := -2.0*(p11*v1*v1 + 2.0*p12*v1*v2 + p22*v2*v2);
      delta := -value/derivative;
      if delta < 1e-10 then
        break;
      end if;
      lambda := lambda + delta;
    end for;
    force := {v1*scale[1], v2*scale[2]};
    constrained := lambda <> 0;
  end solve2;

  function solve3 "Solve the native three-variable tangent QCQP"
    input Real A[3, 3], b[3], scale[3], radius;
    output Real force[3];
    output Boolean constrained;
  protected
    Real a11, a22, a33, a12, a13, a23, b1, b2, b3, det, inv, p11, p22, p33, p12, p13, p23;
    Real v1 = 0, v2 = 0, v3 = 0, lambda = 0, value, derivative, delta;
  algorithm
    force := zeros(3);
    constrained := false;
    b1 := b[1]*scale[1];
    b2 := b[2]*scale[2];
    b3 := b[3]*scale[3];
    a11 := A[1, 1]*scale[1]*scale[1];
    a22 := A[2, 2]*scale[2]*scale[2];
    a33 := A[3, 3]*scale[3]*scale[3];
    a12 := A[1, 2]*scale[1]*scale[2];
    a13 := A[1, 3]*scale[1]*scale[3];
    a23 := A[2, 3]*scale[2]*scale[3];
    for iteration in 1:20 loop
      p11 := (a22 + lambda)*(a33 + lambda) - a23*a23;
      p22 := (a11 + lambda)*(a33 + lambda) - a13*a13;
      p33 := (a11 + lambda)*(a22 + lambda) - a12*a12;
      p12 := a13*a23 - a12*(a33 + lambda);
      p13 := a12*a23 - a13*(a22 + lambda);
      p23 := a12*a13 - a23*(a11 + lambda);
      det := (a11 + lambda)*p11 + a12*p12 + a13*p13;
      if det < 1e-10 then
        return;
      end if;
      inv := 1/det;
      p11 := p11*inv;
      p22 := p22*inv;
      p33 := p33*inv;
      p12 := p12*inv;
      p13 := p13*inv;
      p23 := p23*inv;
      v1 := -p11*b1 - p12*b2 - p13*b3;
      v2 := -p12*b1 - p22*b2 - p23*b3;
      v3 := -p13*b1 - p23*b2 - p33*b3;
      value := v1*v1 + v2*v2 + v3*v3 - radius*radius;
      if value < 1e-10 then
        break;
      end if;
      derivative := -2.0*(p11*v1*v1 + p22*v2*v2 + p33*v3*v3)
        -4.0*(p12*v1*v2 + p13*v1*v3 + p23*v2*v3);
      delta := -value/derivative;
      if delta < 1e-10 then
        break;
      end if;
      lambda := lambda + delta;
    end for;
    force := {v1*scale[1], v2*scale[2], v3*scale[3]};
    constrained := lambda <> 0;
  end solve3;

  function solve5 "Solve the native five-variable tangent QCQP"
    input Real A[5, 5], b[5], scale[5], radius;
    output Real force[5];
    output Boolean constrained;
  protected
    Real scaled[5, 5], shifted[5, 5], lower[5, 5], rhs[5], direction[5];
    Real v[5] = zeros(5);
    Real lambda = 0, value, derivative, delta;
    Integer rank;
  algorithm
    force := zeros(5);
    constrained := false;
    for row in 1:5 loop
      rhs[row] := b[row]*scale[row];
      for column in 1:5 loop
        scaled[row, column] := A[row, column]*scale[row]*scale[column];
      end for;
    end for;
    for iteration in 1:20 loop
      shifted := scaled;
      for axis in 1:5 loop
        shifted[axis, axis] := shifted[axis, axis] + lambda;
      end for;
      (lower, rank) := Cholesky.factor(shifted, 1e-10);
      if rank < 5 then
        return;
      end if;
      v := Cholesky.solveFactored(lower, rhs)*(-1);
      value := BLAS.dot(v, v) - radius*radius;
      if value < 1e-10 then
        break;
      end if;
      direction := Cholesky.solveFactored(lower, v);
      derivative := -2.0*BLAS.dot(v, direction);
      delta := -value/derivative;
      if delta < 1e-10 then
        break;
      end if;
      lambda := lambda + delta;
    end for;
    force := v .* scale;
    constrained := lambda <> 0;
  end solve5;

  annotation(Documentation(info = "<html>
<p>Dense force updates for elliptic contacts of dimension 3, 4, and 6.
The normal ray update, fixed-normal tangent solve, ellipsoid projection,
and cost test follow the multiplication and reduction order in
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_solver.c\">MuJoCo 4.1.0</a>.
Arrays have six force coordinates and five friction coefficients, with
zeros in force and metric entries beyond the active contact dimension.</p>
</html>"));
end PGSCone;
