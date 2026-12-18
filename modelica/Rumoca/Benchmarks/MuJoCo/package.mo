// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks;
package MuJoCo "Reference solvers and replay fixtures for MuJoCo benchmarks"
  annotation(Documentation(info = "<html>
<p><code>Native</code> supplies the CPU reference arithmetic for MuJoCo 4.1.0.
<code>Warp</code> supplies the CUDA reference arithmetic for MuJoCo Warp 4.1.0.
<code>Examples</code> contains the benchmark entry points, model layout data,
and arithmetic checks. These entry points select their reference solver
explicitly. Both references use the integer row codes in
<code>ConstraintState</code> for trace comparisons.</p>
</html>"));
end MuJoCo;
