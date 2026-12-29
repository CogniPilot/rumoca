within Rumoca.Rendering;
model ViewFrustum "Camera near plane, including an optional cropped viewport or off-axis instrument inset"
  input Real verticalAngle(unit="rad") "Vertical field of view of the full frame";
  input Real aspect "Full-frame width divided by height";
  input Real nearDistance(unit="m");
  input Real zoom;
  input Real offsetX, offsetY "Top-left corner in fractions of full width and height";
  input Real width, height "Viewport size relative to the full frame";
  output Real left, right, top, bottom;
protected
  Real fullHeight, fullWidth;
equation
  fullHeight = 2 * nearDistance * tan(0.5 * verticalAngle) / zoom;
  fullWidth = fullHeight * aspect;
  left = (offsetX - 0.5) * fullWidth;
  right = left + width * fullWidth;
  top = (0.5 - offsetY) * fullHeight;
  bottom = top - height * fullHeight;
end ViewFrustum;
