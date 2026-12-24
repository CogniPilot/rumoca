// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model TextureSample "Differentiable bilinear sampling within one fixed-mip texel cell"
  input Real u(min=0,max=1) "Horizontal coordinate within the cell";
  input Real v(min=0,max=1) "Vertical coordinate within the cell";
  input Real c00 "Linear texel value at (0,0)";
  input Real c10 "Linear texel value at (1,0)";
  input Real c01 "Linear texel value at (0,1)";
  input Real c11 "Linear texel value at (1,1)";
  input Real seed "Adjoint supplied by the image loss";
  output Real value "Filtered channel value";
  output Real adjU, adjV "Local UV adjoints";
  output Real adj00, adj10, adj01, adj11 "Contributions to the four texel adjoints";
protected
  Real base, top;
  Real w00, w10, w01, w11;
equation
  w00 = (1-u)*(1-v);
  w10 = u*(1-v);
  w01 = (1-u)*v;
  w11 = u*v;
  value = w00*c00+w10*c10+w01*c01+w11*c11;
  base = (1-u)*c00+u*c10;
  top = (1-u)*c01+u*c11;
  adjU = seed*((1-v)*(c10-c00)+v*(c11-c01));
  adjV = seed*(top-base);
  adj00 = seed*w00;
  adj10 = seed*w10;
  adj01 = seed*w01;
  adj11 = seed*w11;
  annotation(Documentation(info="<html>
<p>Use linear channel values and fractional coordinates inside a single texel cell.
The host chooses the mip level, resolves texture addressing and accumulates the
four adjoint contributions into the corresponding texels. Multiply the UV adjoints
by the mip's width and height when differentiating normalized texture coordinates.
This model evaluates the derivative inside the chosen cell.</p>
</html>"));
end TextureSample;
