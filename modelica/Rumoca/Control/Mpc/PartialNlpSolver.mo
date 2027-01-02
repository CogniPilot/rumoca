within Rumoca.Control.Mpc;

// SPDX-License-Identifier: Apache-2.0

partial function PartialNlpSolver
  "Interface for the per-iteration step solver of the transcribed problem"
  input Real jacobian[:, :]
    "Residual Jacobian with respect to the stacked decision step";
  input Real residual[size(jacobian, 1)] "Residual at the current iterate";
  input Real regularization(min=0.0)
    "Diagonal damping the solver may add where applicable";
  output Real step[size(jacobian, 2)] "Decision-variable step";
  output Boolean accepted "False when the solve must be rejected";
  annotation(Documentation(info="<html>
<p>For a residual of length r and d decision variables, supply an r by d Jacobian. The output
step has d entries. Reject the update if <code>accepted</code> is false, even if a step vector
is present.</p>
</html>"));
end PartialNlpSolver;
