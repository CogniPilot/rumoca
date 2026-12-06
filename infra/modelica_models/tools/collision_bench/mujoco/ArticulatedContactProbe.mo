// SPDX-License-Identifier: Apache-2.0
model ArticulatedContactProbe
  constant Integer dofs = 26;
  constant Integer rows = 48;
  constant Real scaledTolerance = 0;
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
  output Real convergence "Numeric convergence flag for a single FMI read with the step results";
  output Real solverSteps[2] "Accepted Newton steps per supplied block";
protected
  function solveRows
    input Real mass[:, size(mass, 1)];
    input Real jacobian[:, size(mass, 1)];
    input Real regularization[size(jacobian, 1)];
    input Real reference[size(jacobian, 1)];
    input Real free[size(mass, 1)];
    input Real frictionLimit[size(jacobian, 1)];
    input Real warmAcceleration[size(mass, 1)];
    input Real scaledTolerance;
    output Real acceleration[size(mass, 1)];
    output Real force[size(jacobian, 1)];
    output Real convergence;
    output Real solverSteps[2];
  protected
    Boolean converged;
    Integer steps[2];
  algorithm
    (acceleration, force, converged, steps) := Rumoca.Collision.UnilateralSolver.solveTwoBlocksWithStatistics(
      20, 10, mass, jacobian, regularization, reference, free, frictionLimit, warmAcceleration,
      scaledTolerance);
    convergence := if converged then 1 else 0;
    solverSteps := steps;
  end solveRows;
equation
  (acceleration, force, convergence, solverSteps) = solveRows(mass, jacobian, regularization, reference, free,
    frictionLimit, if useWarmStart then warmAcceleration else free, scaledTolerance);
  converged = convergence > 0.5;
end ArticulatedContactProbe;
