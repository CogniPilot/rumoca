// SPDX-License-Identifier: Apache-2.0
within Rumoca;
package Rendering "Rendering and differentiable computer vision"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>Rendering develops Modelica camera and image formation models for differentiable
computer vision. Camera observations can share a model with the scene's geometry,
joint state, calibration and dynamics. The intended applications include fitting
camera calibration and object pose from images and producing sensor observations
for simulated robots.</p>
<p>The examples pass ENU body poses through <code>Simulation.Core.RenderedPort</code>.
The pixel model can run on the CPU or be mapped across independent GPU invocations.
Hard surface visibility in the first example is discontinuous at occlusion boundaries.
Reliable image gradients there require a differentiable visibility model.</p>
</html>"));
end Rendering;
