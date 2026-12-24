// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model SilhouetteSample "Smooth silhouette of a calibrated orthographic view of an ellipsoid"
  input Real x, y "Image-plane metres relative to the known centre";
  input Real radiusX(min=0), radiusY(min=0) "Positive ellipsoid radii in the image-plane directions";
  input Real width(min=0) "Positive transition width in squared normalized radius";
  input Real target(min=0,max=1) "Reference mask value";
  output Real coverage "Smooth foreground coverage";
  output Real loss "Half squared mask error";
  output Real dRadiusX, dRadiusY "Loss derivatives with respect to the visible radii";
protected
  Real sx, sy, edge, residual, gain;
equation
  sx = x/radiusX;
  sy = y/radiusY;
  edge = min(1,max(0,0.5+0.5*(1-sx^2-sy^2)/width));
  coverage = edge^2*(3-2*edge);
  residual = coverage-target;
  loss = 0.5*residual^2;
  gain = residual*6*edge*(1-edge)/width;
  dRadiusX = gain*sx^2/radiusX;
  dRadiusY = gain*sy^2/radiusY;
  annotation(Documentation(info="<html>
<p>For an axis-aligned ellipsoid and an orthographic view along a principal axis,
the visible contour is the ellipse whose radii lie in the image plane.
The smooth transition gives a gradient at this contour. Coverage is a smooth
mask model, so the derivatives are with respect to this model and depend on
its transition width. Use calibrated orthogonal views to constrain all three
radii of the ellipsoid.</p>
</html>"));
end SilhouetteSample;
