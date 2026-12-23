// SPDX-License-Identifier: Apache-2.0
// Sparse Newton gradient arithmetic adapted from MuJoCo Warp 4.1.0, solver.py.
// Copyright 2025 The Newton Developers.
model Agibot089NewtonGradient "Sparse force reconstruction and Newton stopping arithmetic"
  import Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function forceStep
    input Real components[3] "Jacobian entry, row force, and running generalized force";
    output Real force;
  algorithm
    force := fusedMultiplyAdd(components[1], components[2], components[3]);
  end forceStep;

  function evaluateGradient
    input Real massAcceleration, smoothForce, generalizedForce;
    output Real value[2];
  algorithm
    value[1] := NewtonArithmetic.gradientElement(massAcceleration, smoothForce, generalizedForce);
    value[2] := value[1]*value[1];
  end evaluateGradient;

  function evaluateReuse
    input Real scale, gradientSquared, decrement, alpha;
    output Real value[3];
  algorithm
    (value[1], value[2], value[3]) := NewtonArithmetic.rescaleGradient(scale, gradientSquared, decrement, alpha);
  end evaluateReuse;

  function evaluateRecovery
    input Real massAcceleration, smoothForce, gradientValue, gradientScale;
    input Boolean active;
    output Real force;
  algorithm
    force := if active then NewtonArithmetic.recoverForceElement(massAcceleration, smoothForce,
      gradientValue, gradientScale) else 0;
  end evaluateRecovery;

  function evaluateDone
    input Real scale, gradientSquared, decrement, improvement, alpha, tolerance;
    output Real done;
  algorithm
    done := if NewtonArithmetic.converged(scale, gradientSquared, decrement, improvement, alpha, tolerance)
      then 1 else 0;
  end evaluateDone;

  input Real jacobian = 0, rowForce = 0, partialForce = 0;
  input Boolean anyActive = false;
  input Real massAcceleration = 0, smoothForce = 0, generalizedForce = 0, scale = 1;
  input Real gradient = 0, gradientSquared = 0, decrement = 0, improvement = 0, alpha = 0, tolerance = 1e-8;
  output Real grouped = forceStep({jacobian, rowForce, partialForce});
  output Real components[2] = evaluateGradient(massAcceleration, smoothForce, generalizedForce);
  output Real updated[3] = evaluateReuse(scale, gradientSquared, decrement, alpha);
  output Real recovered = evaluateRecovery(massAcceleration, smoothForce, gradient, scale, anyActive);
  output Real done = evaluateDone(scale, gradientSquared, decrement, improvement, alpha, tolerance);
end Agibot089NewtonGradient;
