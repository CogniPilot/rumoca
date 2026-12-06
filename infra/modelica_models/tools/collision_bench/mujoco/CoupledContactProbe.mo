// SPDX-License-Identifier: Apache-2.0
model CoupledContactProbe
  constant Integer rows = 10;
  input Real mass[2, 2] = [2.0, 0; 0, 1.8];
  input Real jacobian[rows, 2] = zeros(rows, 2);
  input Real regularization[rows] = ones(rows);
  input Real reference[rows] = zeros(rows);
  input Real free[2] = zeros(2);
  input Real frictionLimit[rows] = zeros(rows);
  output Real acceleration[2];
  output Real force[rows];
  output Boolean converged;
equation
  (acceleration, force, converged) = Rumoca.Collision.UnilateralSolver.solve(
    mass, jacobian, regularization, reference, free, frictionLimit=frictionLimit);
end CoupledContactProbe;
