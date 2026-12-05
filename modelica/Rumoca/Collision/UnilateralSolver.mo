// SPDX-License-Identifier: Apache-2.0
within Rumoca.Collision;
package UnilateralSolver "Newton solve for coupled unilateral constraint rows"
  function solve "Solve generalized acceleration with regularized nonnegative contact forces"
    input Real mass[:, size(mass, 1)] "Symmetric positive-definite generalized mass";
    input Real jacobian[:, size(mass, 1)] "Normal or friction pyramid row Jacobians";
    input Real regularization[size(jacobian, 1)] "Positive diagonal constraint regularization";
    input Real reference[size(jacobian, 1)] "Reference constraint accelerations";
    input Real free[size(mass, 1)] "Acceleration in the absence of constraints";
    input Real tolerance = 1e-10 "Maximum absolute gradient at the returned acceleration";
    input Integer maxIterations = 24 "Maximum Newton steps";
    output Real acceleration[size(free, 1)];
    output Real force[size(reference, 1)] "Nonnegative row multipliers";
    output Boolean converged;
  protected
    Real residual[size(reference, 1)];
    Real gradient[size(free, 1)];
  algorithm
    assert(maxIterations > 0 and tolerance > 0, "The Newton iteration controls must be positive");
    for i in 1:size(reference, 1) loop
      assert(regularization[i] > 0, "Constraint regularization must be positive");
    end for;
    acceleration := free;
    residual := jacobian * acceleration - reference;
    (force, gradient) := evaluate(mass, jacobian, regularization, acceleration - free, residual);
    for iteration in 1:maxIterations loop
      if max(abs(gradient)) > tolerance then
        acceleration := newtonStep(mass, jacobian, regularization, acceleration, gradient, residual);
        residual := jacobian * acceleration - reference;
        (force, gradient) := evaluate(mass, jacobian, regularization, acceleration - free, residual);
      end if;
    end for;
    converged := max(abs(gradient)) <= tolerance;
    annotation(Documentation(info="<html>
<p>Minimizes the generalized inertia-weighted departure from free acceleration
plus the sum of squared negative constraint residuals divided by their
regularizations. Newton's matrix includes exactly the active quadratic terms.
The line search follows the piecewise quadratic objective across active-set
changes. See the primal formulation in the
<a href='https://mujoco.readthedocs.io/en/3.11.0/computation/index.html#constraint-solver'>MuJoCo computation reference</a>.</p>
<p>Each input row has a nonnegative multiplier. A caller can supply a
frictionless normal or the rays of a pyramidal friction cone. The caller owns
collision detection, row assembly and the mapping back to physical contact
wrenches. Equality rows and elliptic cones require different cost terms.</p>
</html>"));
  end solve;

protected
  function evaluate
    input Real mass[:, size(mass, 1)];
    input Real jacobian[:, size(mass, 1)];
    input Real regularization[size(jacobian, 1)];
    input Real correction[size(mass, 1)];
    input Real residual[size(jacobian, 1)];
    output Real force[size(residual, 1)];
    output Real gradient[size(correction, 1)];
  algorithm
    for i in 1:size(residual, 1) loop
      force[i] := max(0, -residual[i] / regularization[i]);
    end for;
    gradient := mass * correction - transpose(jacobian) * force;
  end evaluate;

  function newtonStep
    input Real mass[:, size(mass, 1)];
    input Real jacobian[:, size(mass, 1)];
    input Real regularization[size(jacobian, 1)];
    input Real acceleration[size(mass, 1)];
    input Real gradient[size(mass, 1)];
    input Real residual[size(jacobian, 1)];
    output Real candidate[size(acceleration, 1)];
  protected
    Real hessian[size(mass, 1), size(mass, 2)];
    Real rhs[size(mass, 1), 1];
    Real update[size(mass, 1), 1];
    Real direction[size(mass, 1)];
    Real rowDirection[size(jacobian, 1)];
    Real linearTerm;
    Real curvature;
    Real lower;
    Real upper;
    Real alpha;
    Boolean solved;
  algorithm
    hessian := mass;
    for row in 1:size(residual, 1) loop
      if residual[row] < 0 then
        hessian := hessian + outerProduct(jacobian[row, :], jacobian[row, :]) / regularization[row];
      end if;
    end for;
    rhs := zeros(size(mass, 1), 1);
    rhs[:, 1] := -gradient;
    (update, solved) := Rumoca.LinearAlgebra.solveSPD(hessian, rhs);
    assert(solved, "Unilateral constraint Newton system requires positive-definite mass");
    direction := update[:, 1];
    rowDirection := jacobian * direction;
    linearTerm := gradient * direction;
    curvature := direction * (mass * direction);
    alpha := 1;
    lower := 0;
    upper := 1;
    if lineSlope(linearTerm, curvature, residual, rowDirection, regularization, alpha) > 0 then
      for i in 1:40 loop
        alpha := (lower + upper) / 2;
        if lineSlope(linearTerm, curvature, residual, rowDirection, regularization, alpha) > 0 then
          upper := alpha;
        else
          lower := alpha;
        end if;
      end for;
    end if;
    candidate := acceleration + alpha * direction;
  end newtonStep;

  function lineSlope
    input Real linearTerm;
    input Real curvature;
    input Real residual[:];
    input Real direction[size(residual, 1)];
    input Real regularization[size(residual, 1)];
    input Real alpha;
    output Real slope;
  algorithm
    slope := linearTerm + alpha * curvature;
    for i in 1:size(residual, 1) loop
      slope := slope + direction[i] * (min(0, residual[i] + alpha * direction[i])
        - min(0, residual[i])) / regularization[i];
    end for;
  end lineSlope;
end UnilateralSolver;
