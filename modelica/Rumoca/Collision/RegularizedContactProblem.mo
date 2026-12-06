// SPDX-License-Identifier: Apache-2.0
within Rumoca.Collision;
model RegularizedContactProblem "Generalized dynamics with unilateral and bounded friction constraints"
  parameter Integer dofs(min = 1);
  parameter Integer rows(min = 0);
  input Real mass[dofs, dofs] "Symmetric positive-definite generalized inertia";
  input Real freeAcceleration[dofs] "Generalized acceleration without the constraints";
  input Real jacobian[rows, dofs] "Constraint directions in generalized coordinates";
  input Real reference[rows] "Reference constraint acceleration";
  input Real regularization[rows](each min = 0) "Strictly positive diagonal constraint regularization";
  input Real frictionLimit[rows](each min = 0) "Positive for bounded friction, zero for a unilateral row";
  output Real acceleration[dofs];
  output Real force[rows] "Unilateral or signed bounded constraint multipliers";
protected
  Real residual[rows];
equation
  mass * (acceleration - freeAcceleration) = transpose(jacobian) * force;
  residual = jacobian * acceleration - reference;
  for row in 1:rows loop
    regularization[row] * force[row] = noEvent(
      if frictionLimit[row] > 0 then
        max(-regularization[row] * frictionLimit[row],
          min(regularization[row] * frictionLimit[row], -residual[row]))
      else max(0, -residual[row]));
  end for;
  annotation(Documentation(info="<html>
<p>Describes the force balance and regularized constitutive relations for an
arbitrary set of generalized coordinates and constraint rows. A unilateral
row can be a frictionless normal, a joint limit, or a direction of a
pyramidal contact cone. A bounded row models signed dry friction.</p>
<p>See E. Todorov, <a href='https://homes.cs.washington.edu/~todorov/papers/TodorovICRA14.pdf'>
Convex and Analytically-Invertible Dynamics with Contacts and Constraints</a>,
ICRA 2014.</p>
</html>"));
end RegularizedContactProblem;
