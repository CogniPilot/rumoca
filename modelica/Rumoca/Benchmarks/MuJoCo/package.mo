// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks;
package MuJoCo "Reference arithmetic for MuJoCo comparisons"
  annotation(Documentation(info = "<html>
<p>Use <code>Native</code> for CPU comparisons and <code>Warp</code>
for CUDA comparisons against MuJoCo 4.1. The benchmark selects the
solver explicitly. These packages contain reference arithmetic for
comparing prepared solver inputs and measuring each implementation.</p>
</html>"));
end MuJoCo;
