// SPDX-License-Identifier: Apache-2.0
model ArticulatedContactProbe
  constant Integer dofs = 26;
  constant Integer rows = 48;
  input Real mass[dofs, dofs] = identity(dofs);
  input Real jacobian[rows, dofs] = zeros(rows, dofs);
  input Real regularization[rows] = ones(rows);
  input Real reference[rows] = zeros(rows);
  input Real free[dofs] = zeros(dofs);
  input Real frictionLimit[rows] = zeros(rows);
  input Boolean useWarmStart = false;
  input Real warmAcceleration[dofs] = zeros(dofs);
  output Real acceleration[dofs];
  output Real force[rows];
  output Boolean converged;
protected
  function solveRows
    input Real mass[:, size(mass, 1)];
    input Real jacobian[:, size(mass, 1)];
    input Real regularization[size(jacobian, 1)];
    input Real reference[size(jacobian, 1)];
    input Real free[size(mass, 1)];
    input Real frictionLimit[size(jacobian, 1)];
    input Real warmAcceleration[size(mass, 1)];
    output Real acceleration[size(mass, 1)];
    output Real force[size(jacobian, 1)];
    output Real convergence;
  protected
    Boolean converged;
  algorithm
    (acceleration, force, converged) := Rumoca.Collision.UnilateralSolver.solve(
      mass, jacobian, regularization, reference, free, frictionLimit=frictionLimit,
      warmAcceleration=warmAcceleration);
    convergence := if converged then 1 else 0;
  end solveRows;
  Real convergence;
equation
  (acceleration, force, convergence) = solveRows(mass, jacobian, regularization, reference, free,
    frictionLimit, if useWarmStart then warmAcceleration else free);
  converged = convergence > 0.5;
end ArticulatedContactProbe;
