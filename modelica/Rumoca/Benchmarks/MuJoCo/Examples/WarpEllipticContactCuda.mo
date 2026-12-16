// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
model WarpEllipticContactCuda "Replay one prepared Warp elliptic contact on CUDA"
  import Rumoca.Benchmarks.MuJoCo.Warp.EllipticCone;
  import Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;

  function evaluate "Evaluate the contact and the corresponding dense Newton Hessian"
    input Real residual[6], inverseRegularization[6], friction[5], muScale;
    input Integer dimension;
    input Real jacobian[6, :], mass[:];
    input Integer massRow[size(mass, 1)], massColumn[size(mass, 1)], activeAxes, rowCapacity;
    output Real force[6];
    output Integer state[6];
    output Real coefficients[6, 6], weight[6];
    output Real hessian[size(jacobian, 2), size(jacobian, 2)];
  protected
    Real effectiveJacobian[6, size(jacobian, 2)], effectiveWeight[6];
  algorithm
    (force, state, coefficients, weight) :=
      EllipticCone.evaluate(residual, inverseRegularization, friction, muScale, dimension);
    (effectiveJacobian, effectiveWeight) :=
      EllipticCone.hessianRows(jacobian, inverseRegularization, state, coefficients, weight, dimension);
    hessian := NewtonArithmetic.weightedHessian(mass, massRow, massColumn,
      cat(1, effectiveJacobian, zeros(rowCapacity - 6, size(jacobian, 2))),
      cat(1, effectiveWeight, zeros(rowCapacity - 6)), activeAxes, dimension, rowCapacity);
  end evaluate;

  parameter Integer axes(min = 1) = 8 "Number of columns including padding" annotation(Evaluate = true);
  parameter Integer packedEntries(min = 1) = 28 annotation(Evaluate = true);
  parameter Integer rowCapacity(min = 6) = 8 "Constraint rows including tile padding" annotation(Evaluate = true);
  input Real residual[6], inverseRegularization[6], friction[5], muScale;
  input Integer dimension(start = 3);
  input Real jacobian[6, axes], mass[packedEntries];
  input Integer massRow[packedEntries](each start = 1), massColumn[packedEntries](each start = 1);
  input Integer activeAxes(start = 7);
  output Real force[6], coefficients[6, 6], weight[6];
  output Integer state[6];
  output Real hessian[axes, axes];
protected
  Clock tick = Clock(1, 1000);
equation
  when tick then
    (force, state, coefficients, weight, hessian) = evaluate(sample(residual), sample(inverseRegularization),
      sample(friction), sample(muScale), sample(dimension), sample(jacobian), sample(mass), sample(massRow),
      sample(massColumn), sample(activeAxes), rowCapacity);
  end when;

  annotation(Documentation(info = "<html>
<p>Supply one prepared contact of dimension 3, 4, or 6, with the
normal row first. Supply its dense Jacobian and the packed lower
triangle of the inertia with one-based row and column indices. The
fixture publishes the force, region, virtual Hessian coefficients and
weights, and the upper-triangle inertia plus the dense constraint
contribution. Use zeros for the padded Jacobian entries. Select Binary32
call arithmetic and the <code>nvptx-f32</code> device profile.</p>
</html>"));
end WarpEllipticContactCuda;
