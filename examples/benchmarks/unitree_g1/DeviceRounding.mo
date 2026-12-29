// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
package DeviceRounding "Binary32 deployment used by the reference CUDA rollout"
  pure function inverseRoot
    input Real x;
    output Real y;
    external "C" y = rumoca_ptx_rsqrt_approx_f32(x);
  end inverseRoot;

  function inverseNorm "The reference rounds the reciprocal square root in a single operation"
    input Real q[4];
    output Real scale;
  algorithm
    scale := inverseRoot(Rumoca.MultiBodyLie.FusedKinematics.normSquared(q));
  end inverseNorm;

  function solve = Rumoca.LinearAlgebra.ColumnCholesky.solve(
    redeclare function inverseRoot = DeviceRounding.inverseRoot);
  function newton = Rumoca.MultiBodyLie.UnilateralNewton.solve(
    redeclare function linearSolve = DeviceRounding.solve);
  function integrate = Rumoca.MultiBodyLie.FusedKinematics.floatingStep(
    redeclare function inverseRoot = DeviceRounding.inverseRoot);
  function applyRate = RumPakStd.Entities.UnitreeG1.Constrained.integrateRate(
    redeclare function integrate = DeviceRounding.integrate,
    redeclare function linearSolve = DeviceRounding.solve);
  function advance = RumPakStd.Entities.UnitreeG1.Constrained.advance(
    redeclare function applyRate = DeviceRounding.applyRate,
    redeclare function newton = DeviceRounding.newton);
end DeviceRounding;
