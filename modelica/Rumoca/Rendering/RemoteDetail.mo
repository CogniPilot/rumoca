within Rumoca.Rendering;
model RemoteDetail "Projected diameter below one pixel at the near side of the remote vehicle"
  input Real deltaX, deltaY, deltaZ, forwardX, forwardY, forwardZ;
  input Real extent, pixels, projectionY;
  output Real cutoff;
protected
  Real depth;
equation
  depth = deltaX*forwardX + deltaY*forwardY + deltaZ*forwardZ - extent;
  cutoff = max(0, min(0.17*extent, 2*depth/max(1e-12,pixels*projectionY)));
end RemoteDetail;
