// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Collision;
package MuJoCoPrimal "Native primal solver operations for scalar constraint rows"
  import Rumoca.LinearAlgebra.MuJoCoBLAS;
  import Rumoca.LinearAlgebra.MuJoCoCholesky;
  import Rumoca.Collision.MuJoCoLineSearch;

  constant Integer Satisfied = 0 "Satisfied unilateral row";
  constant Integer Quadratic = 1 "Quadratic cost region";
  constant Integer LinearNegative = 2 "Negative linear friction region";
  constant Integer LinearPositive = 3 "Positive linear friction region";

  function constraints "Compute row force, state, and cost in native constraint order"
    input Real residual[:] "Constraint acceleration minus reference";
    input Real inverseRegularization[size(residual, 1)] "Native D";
    input Real regularization[size(residual, 1)] "Native R";
    input Real frictionLoss[size(residual, 1)];
    input Integer equalities "Number of leading equality rows";
    input Integer frictionRows "Number of friction rows after the equalities";
    output Real force[size(residual, 1)];
    output Integer state[size(residual, 1)];
    output Real cost;
  protected
    Real value;
    Real limit;
  algorithm
    cost := 0;
    force := zeros(size(residual, 1));
    for row in 1:size(residual, 1) loop
      value := residual[row];
      state[row] := Quadratic;
      if row > equalities + frictionRows and value >= 0 then
        state[row] := Satisfied;
      elseif row > equalities and row <= equalities + frictionRows then
        limit := frictionLoss[row];
        if value <= (-regularization[row])*limit then
          cost := cost + ((-0.5*regularization[row])*limit*limit - limit*value);
          force[row] := limit;
          state[row] := LinearNegative;
        elseif value >= regularization[row]*limit then
          cost := cost + ((-0.5*regularization[row])*limit*limit + limit*value);
          force[row] := -limit;
          state[row] := LinearPositive;
        end if;
      end if;
      if state[row] == Quadratic then
        force[row] := (-inverseRegularization[row])*value;
        cost := cost + 0.5*inverseRegularization[row]*value*value;
      end if;
    end for;
  end constraints;

  function point "Evaluate a primal point using the maintained mass and constraint products"
    input Real jacobian[:, :];
    input Real acceleration[size(jacobian, 2)];
    input Real smoothAcceleration[size(acceleration, 1)];
    input Real smoothForce[size(acceleration, 1)];
    input Real massAcceleration[size(acceleration, 1)] "Current mass times acceleration";
    input Real residual[size(jacobian, 1)] "Current Jacobian times acceleration minus reference";
    input Real inverseRegularization[size(residual, 1)];
    input Real regularization[size(residual, 1)];
    input Real frictionLoss[size(residual, 1)];
    input Integer equalities;
    input Integer frictionRows;
    output Real force[size(residual, 1)];
    output Integer state[size(residual, 1)];
    output Real generalizedForce[size(acceleration, 1)];
    output Real gradient[size(acceleration, 1)];
    output Real cost;
    output Real gaussCost;
  protected
    Real correction;
  algorithm
    (force, state, cost) := constraints(residual, inverseRegularization, regularization,
      frictionLoss, equalities, frictionRows);
    generalizedForce := MuJoCoBLAS.transposeMultiply(jacobian, force);
    gaussCost := 0;
    for axis in 1:size(acceleration, 1) loop
      correction := massAcceleration[axis] - smoothForce[axis];
      gaussCost := gaussCost + 0.5*correction*(acceleration[axis] - smoothAcceleration[axis]);
      gradient[axis] := correction - generalizedForce[axis];
    end for;
    cost := cost + gaussCost;
  end point;

  function warmStart "Choose the lower-cost acceleration for the first primal iterate"
    input Real massValues[:];
    input Integer massColumns[size(massValues, 1)];
    input Integer massRowEnd[:];
    input Real jacobian[:, size(massRowEnd, 1)];
    input Real smoothAcceleration[size(massRowEnd, 1)];
    input Real previousAcceleration[size(massRowEnd, 1)];
    input Real reference[size(jacobian, 1)];
    input Real smoothResidual[size(jacobian, 1)] "Native efc_b from the smooth acceleration";
    input Real inverseRegularization[size(jacobian, 1)];
    input Real regularization[size(jacobian, 1)];
    input Real frictionLoss[size(jacobian, 1)];
    input Integer equalities;
    input Integer frictionRows;
    input Boolean enabled = true;
    output Real acceleration[size(massRowEnd, 1)];
  protected
    Real residual[size(jacobian, 1)];
    Real change[size(massRowEnd, 1)];
    Real massChange[size(massRowEnd, 1)];
    Real warmCost;
    Real smoothCost;
  algorithm
    acceleration := smoothAcceleration;
    if enabled then
      residual := MuJoCoBLAS.multiply(jacobian, previousAcceleration) - reference;
      (,, warmCost) := constraints(residual, inverseRegularization, regularization,
        frictionLoss, equalities, frictionRows);
      change := previousAcceleration - smoothAcceleration;
      massChange := MuJoCoBLAS.symmetricMultiply(massValues, massColumns, massRowEnd, change);
      warmCost := warmCost + 0.5*MuJoCoBLAS.dot(change, massChange, size(change, 1));
      (,, smoothCost) := constraints(smoothResidual, inverseRegularization, regularization,
        frictionLoss, equalities, frictionRows);
      if not (warmCost > smoothCost) then
        acceleration := previousAcceleration;
      end if;
    end if;
  end warmStart;

  function hessian "Assemble the lower triangle of the native quadratic Hessian"
    input Real massValues[:];
    input Integer massColumns[size(massValues, 1)];
    input Integer massRowEnd[:];
    input Real jacobian[:, size(massRowEnd, 1)];
    input Real inverseRegularization[size(jacobian, 1)];
    input Integer state[size(jacobian, 1)];
    output Real H[size(massRowEnd, 1), size(massRowEnd, 1)];
  protected
    Integer n = size(massRowEnd, 1);
    Integer previousEnd = 0;
    Integer entry;
    Real weighted;
  algorithm
    H := zeros(n, n);
    for row in 1:size(jacobian, 1) loop
      if state[row] == Quadratic and inverseRegularization[row] <> 0 then
        for axis in 1:n loop
          if jacobian[row, axis] <> 0 then
            weighted := jacobian[row, axis]*inverseRegularization[row];
            for column in 1:axis loop
              H[axis, column] := H[axis, column] + jacobian[row, column]*weighted;
            end for;
          end if;
        end for;
      end if;
    end for;
    for row in 1:n loop
      for offset in 1:size(massValues, 1) loop
        entry := previousEnd + offset;
        if entry > massRowEnd[row] then
          break;
        end if;
        H[row, massColumns[entry]] := H[row, massColumns[entry]] + massValues[entry];
      end for;
      previousEnd := massRowEnd[row];
    end for;
  end hessian;

  function solveUnilateral "Run the native dense Newton iteration for unilateral rows"
    input Real massValues[:] "Packed lower-triangle inertia";
    input Integer massColumns[size(massValues, 1)];
    input Integer massRowEnd[:];
    input Real massFactor[size(massValues, 1)] "Native L-transpose D L inertia factor";
    input Real inverseMassDiagonal[size(massRowEnd, 1)];
    input Real jacobian[:, size(massRowEnd, 1)];
    input Real smoothAcceleration[size(massRowEnd, 1)];
    input Real smoothForce[size(massRowEnd, 1)];
    input Real previousAcceleration[size(massRowEnd, 1)];
    input Real reference[size(jacobian, 1)];
    input Real smoothResidual[size(jacobian, 1)] "Residual supplied by smooth dynamics";
    input Real inverseRegularization[size(jacobian, 1)];
    input Real regularization[size(jacobian, 1)];
    input Real tolerance = 1e-8;
    input Real searchTolerance = 0.01 "Multiplier of the solver tolerance";
    input Integer iterationLimit = 100;
    input Integer evaluationLimit = 50;
    input Boolean enableWarmStart = true;
    output Real acceleration[size(massRowEnd, 1)];
    output Real force[size(jacobian, 1)];
    output Real generalizedForce[size(massRowEnd, 1)];
    output Integer iterations;
  protected
    Integer n = size(massRowEnd, 1);
    Integer rows = size(jacobian, 1);
    Real frictionLoss[rows] = zeros(rows);
    Real ma[n];
    Real residual[rows];
    Real gradient[n];
    Integer state[rows];
    Integer oldState[rows];
    Real trace;
    Real scale;
    Real preconditioned[n];
    Real direction[n];
    Real md[n];
    Real jd[rows];
    Real searchNorm;
    Real alpha;
    Real improvement;
    Real scaledGradient;
    Real decrement;
    Real factor[n, n];
    Integer rank;
    Boolean smallGradient;
  algorithm
    iterations := 0;
    acceleration := smoothAcceleration;
    force := zeros(rows);
    generalizedForce := zeros(n);
    if rows > 0 then
      acceleration := warmStart(massValues, massColumns, massRowEnd, jacobian,
        smoothAcceleration, previousAcceleration, reference, smoothResidual,
        inverseRegularization, regularization, frictionLoss, 0, 0, enableWarmStart);
      ma := MuJoCoBLAS.symmetricMultiply(massValues, massColumns, massRowEnd, acceleration);
      residual := MuJoCoBLAS.multiply(jacobian, acceleration) - reference;
      (force, state, generalizedForce, gradient,,) := point(jacobian, acceleration,
        smoothAcceleration, smoothForce, ma, residual, inverseRegularization,
        regularization, frictionLoss, 0, 0);

      trace := 0;
      for axis in 1:n loop
        trace := trace + massValues[massRowEnd[axis]];
      end for;
      scale := 1/max(1e-15, trace);
      preconditioned := MuJoCoBLAS.solveLD(massFactor, massColumns, massRowEnd, inverseMassDiagonal, gradient);
      smallGradient := scale*sqrt(MuJoCoBLAS.dot(gradient, gradient, n)) < tolerance;
      decrement := max(0, 0.5*scale*MuJoCoBLAS.dot(gradient, preconditioned, n));
      if not (decrement < tolerance and smallGradient) then
        (factor,) := MuJoCoCholesky.factor(hessian(massValues, massColumns, massRowEnd,
          jacobian, inverseRegularization, state));
        preconditioned := MuJoCoCholesky.solveFactored(factor, gradient);
        decrement := max(0, 0.5*scale*MuJoCoBLAS.dot(gradient, preconditioned, n));
        if not (smallGradient and decrement < tolerance) then
          for iteration in 1:iterationLimit loop
            direction := preconditioned*(-1);
            searchNorm := sqrt(MuJoCoBLAS.dot(direction, direction, n));
            if searchNorm < 1e-15 then
              break;
            end if;
            md := MuJoCoBLAS.symmetricMultiply(massValues, massColumns, massRowEnd, direction);
            jd := MuJoCoBLAS.multiply(jacobian, direction);
            (alpha, improvement,) := MuJoCoLineSearch.minimize(residual, jd, inverseRegularization,
              MuJoCoBLAS.dot(direction, ma, n) - MuJoCoBLAS.dot(smoothForce, direction, n),
              0.5*MuJoCoBLAS.dot(direction, md, n),
              (tolerance*searchTolerance)*searchNorm/scale, evaluationLimit);
            if alpha == 0 then
              break;
            end if;

            acceleration := acceleration + direction*alpha;
            ma := ma + md*alpha;
            residual := residual + jd*alpha;
            oldState := state;
            (force, state, generalizedForce, gradient,,) := point(jacobian, acceleration,
              smoothAcceleration, smoothForce, ma, residual, inverseRegularization,
              regularization, frictionLoss, 0, 0);
            for row in 1:rows loop
              if (oldState[row] == Quadratic) <> (state[row] == Quadratic) then
                (factor, rank) := MuJoCoCholesky.update(factor,
                  jacobian[row, :]*sqrt(inverseRegularization[row]), state[row] == Quadratic);
                if rank < n then
                  (factor,) := MuJoCoCholesky.factor(hessian(massValues, massColumns, massRowEnd,
                    jacobian, inverseRegularization, state));
                  break;
                end if;
              end if;
            end for;
            preconditioned := MuJoCoCholesky.solveFactored(factor, gradient);
            improvement := scale*improvement;
            scaledGradient := scale*sqrt(MuJoCoBLAS.dot(gradient, gradient, n));
            decrement := max(0, 0.5*scale*MuJoCoBLAS.dot(gradient, preconditioned, n));
            iterations := iteration;
            if (improvement > 0 and improvement < tolerance)
              or scaledGradient < tolerance or decrement < tolerance then
              break;
            end if;
          end for;
        end if;
      end if;
    end if;
    annotation(Documentation(info = "<html>
<p>Solves a single dense-Jacobian problem with unilateral rows, such as
pyramidal contact. Packed inertia rows and their factor are the inputs
from smooth dynamics. The acceleration, mass product and constraint
residual advance together after every accepted line search.</p>
</html>"));
  end solveUnilateral;

  annotation(Documentation(info = "<html>
<p>Primal arithmetic for equality, dry-friction and unilateral rows in
MuJoCo's native dense-Jacobian solver. The mass uses packed lower-triangle
rows. Supply both regularization and inverse regularization from contact
preparation. The solver uses both values directly.</p>
<p>The matrix products, costs, and gradient follow
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_solver.c\">the native solver</a>
with binary64 arithmetic and separate product and sum rounding.</p>
</html>"));
end MuJoCoPrimal;
