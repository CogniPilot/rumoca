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
  output Real acceleration[dofs];
  output Real force[rows];
  output Boolean converged;
equation
  (acceleration, force, converged) = Rumoca.Collision.UnilateralSolver.solve(
    mass, jacobian, regularization, reference, free, frictionLimit=frictionLimit);
end ArticulatedContactProbe;
