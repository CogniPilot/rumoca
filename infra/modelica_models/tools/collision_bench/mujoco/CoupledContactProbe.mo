// SPDX-License-Identifier: Apache-2.0
model CoupledContactProbe
  input Real mass[2, 2] = [2.0, 0; 0, 1.8];
  input Real jacobian[8, 2] = zeros(8, 2);
  input Real regularization[8] = ones(8);
  input Real reference[8] = zeros(8);
  input Real free[2] = zeros(2);
  output Real acceleration[2];
  output Real force[8];
  output Boolean converged;
equation
  (acceleration, force, converged) = Rumoca.Collision.UnilateralSolver.solve(
    mass, jacobian, regularization, reference, free);
end CoupledContactProbe;
