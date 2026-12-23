// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities;
package AgibotA3Ultra "Floating-base simulation system for the AGIBOT A3 Ultra"
  annotation(Documentation(info="<html>
<p>Continuous reduced-coordinate dynamics for the A3 Ultra. Supply a
<code>Geometry</code> binding generated from the vendor's matching robot
description. Robot descriptions and meshes are distributed separately by
AGIBOT under their original license.</p>
<p>Extend <a href='modelica://RumPakStd.Entities.AgibotA3Ultra.VelocityTrainingPlant'>VelocityTrainingPlant</a>
and bind <code>rig</code> to the imported geometry to simulate the flat-ground
walking task. Supply a planar <code>command</code> and normalized joint
<code>action</code>. The model provides the observation, reward, and next
state. <a href='modelica://RumPakStd.Entities.AgibotA3Ultra.VelocityTask'>VelocityTask</a>
defines the policy channels and reward equations.</p>
</html>"));
end AgibotA3Ultra;
