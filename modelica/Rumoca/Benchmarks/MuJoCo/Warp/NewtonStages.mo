// SPDX-License-Identifier: Apache-2.0
// Newton iteration and blocked factor operations adapted from MuJoCo Warp 4.1.0,
// solver.py and block_cholesky.py. Copyright 2025 The Newton Developers.
// Copyright 2026 CogniPilot Foundation.
within Rumoca.Benchmarks.MuJoCo.Warp;
package NewtonStages "Scalar operations shared by dense and blocked Newton launches"
  import Arithmetic = Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function gradientAndSquare
    input Real smoothForce, constraintForce, massForce;
    output Real gradient, square;
  algorithm
    gradient := Arithmetic.gradientElement(massForce, smoothForce, constraintForce);
    square := gradient * gradient;
  end gradientAndSquare;

  function stopping
    input Real inertia, norm, decrement, improvement, alpha, tolerance;
    input Integer iteration, limit;
    output Integer nextIteration;
    output Boolean finished, overflow;
  protected
    Boolean converged, reachedLimit;
  algorithm
    nextIteration := iteration + 1;
    converged := Arithmetic.converged(inertia, norm, decrement, improvement, alpha, tolerance);
    reachedLimit := nextIteration == limit;
    finished := converged or reachedLimit;
    overflow := not converged and reachedLimit;
  end stopping;

  function recover
    input Real massAcceleration, smoothForce, gradient, scale;
    input Boolean active;
    output Real force;
  algorithm
    force := if active then
      Arithmetic.recoverForceElement(massAcceleration, smoothForce, gradient, scale) else 0;
  end recover;

  function update
    input Real scale, norm, decrement, alpha;
    input Boolean changed;
    output Real nextScale, nextNorm, nextDecrement;
  algorithm
    if changed then
      nextScale := 1;
      nextNorm := 0;
      nextDecrement := 0;
    else
      (nextScale, nextNorm, nextDecrement) := Arithmetic.rescaleGradient(scale, norm, decrement, alpha);
    end if;
  end update;

  pure function pivotScale
    input Real pivot;
    output Real scale;
    external "C" scale = rumoca_ptx_rsqrt_approx_f32(pivot);
  end pivotScale;

  function factorPivot
    input Real pivot;
    output Real values[2] "Reciprocal root and stored diagonal";
  protected
    Real scale;
  algorithm
    scale := pivotScale(pivot);
    values := {scale, pivot*scale};
  end factorPivot;

  function inverseDiagonal
    input Real diagonal;
    output Real inverse[1];
  algorithm
    inverse := {1/diagonal};
  end inverseDiagonal;

  function scaleEntry
    input Real operands[2];
    output Real scaled;
  algorithm
    scaled := operands[1]*operands[2];
  end scaleEntry;

  function eliminateEntry
    input Real operands[3] "Entry and the two pivot contributions";
    output Real updated;
  algorithm
    updated := fusedMultiplyAdd(-operands[2], operands[3], operands[1]);
  end eliminateEntry;

  function accumulateProduct
    input Real a, b, prior;
    output Real accumulated[1];
  algorithm
    accumulated := {fusedMultiplyAdd(a, b, prior)};
  end accumulateProduct;

  function subtractSum
    input Real base, sum;
    output Real updated[1];
  algorithm
    updated := {base - sum};
  end subtractSum;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Warp.NewtonStages.gradientAndSquare\">gradientAndSquare</a>
returns a gradient component and its square for accumulation across coordinates. When
inspecting
<a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Warp.NewtonStages.stopping\">stopping</a>,
read both status flags. Reaching the iteration limit sets <code>finished</code> even
if the convergence check failed. In that case <code>overflow</code> is true.</p>
</html>"));
end NewtonStages;
