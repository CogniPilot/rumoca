// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities;
package UnitreeG1 "Unitree G1 humanoid with the 29 joint drives of the mjlab tracking fixture"
  annotation(Documentation(info="<html>
<p>Use <a href='modelica://RumPakStd.Entities.UnitreeG1.System'>System</a> for the
world-coupled G1 with the constrained training solver, scene contacts and link poses.</p>
<p>Simulate <a href='modelica://RumPakStd.Entities.UnitreeG1.Plant'>Plant</a>
for a floating-base G1 with joint setpoints. Position and velocity use the
ordering of the <a href='https://github.com/sailab-ai/NablaEngine/blob/ac6f419/fixtures/mjlab/README.md'>G1 training fixture</a>.
The root has world position, a scalar-first quaternion, world linear velocity
and body angular velocity. The remaining coordinates are the 29 hinges in tree order.</p>
<p>The standalone Plant uses Rumoca articulated-body dynamics, implicit joint damping
and a regularized contact law. Contact response differs from the fixture's
constrained Newton solve. Run the free-flight regression to check the imported
mechanics independently of contact. The model data retain the Unitree license
in Resources.</p>
</html>"));
end UnitreeG1;
