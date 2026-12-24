// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model VisibilityEdge "Box-filtered radiance and translation derivative of a straight visibility boundary"
  input Real normalX, normalY "Unit image-plane normal pointing from the low side to the high side";
  input Real width(min=1e-9)=1 "Pixel footprint width";
  input Real height(min=1e-9)=1 "Pixel footprint height";
  input Real offset "Signed displacement along the normal from the pixel centre to the boundary";
  input Real low[3] "Visible linear RGB on the side where projected position is below offset";
  input Real high[3] "Visible linear RGB on the side where projected position is above offset";
  output Real coverage "Fraction of the pixel on the low side";
  output Real rgb[3] "Pixel-filtered linear RGB";
  output Real dRgbOffset[3] "Derivative of pixel radiance with respect to normal edge displacement";
protected
  StraightEdgeCoverage edge(normalX=normalX,normalY=normalY,width=width,height=height,offset=offset);
equation
  coverage = edge.coverage;
  for channel in 1:3 loop
    rgb[channel] = high[channel] + coverage*(low[channel]-high[channel]);
    dRgbOffset[channel] = edge.density*(low[channel]-high[channel]);
  end for;
  annotation(Documentation(info="<html>
<p>A line divides a rectangular pixel footprint into two regions of constant
visible radiance. The projection of a uniformly distributed point in the
footprint onto the unit edge normal is the sum of two independent uniform
variables. Its cumulative distribution is coverage and its density is the
change in coverage as the edge moves.</p>
<p>Evaluate visibility on both sides of the candidate edge before supplying its
colors. A fully hidden edge has equal visible radiance on both sides and
contributes zero. Compose <code>dRgbOffset</code> with the projected edge
motion from the scene parameters. Multiple boundaries, changing orientation,
varying surface radiance, and indirect visibility require additional terms.</p>
</html>"));
end VisibilityEdge;
