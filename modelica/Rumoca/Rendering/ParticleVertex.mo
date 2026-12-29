within Rumoca.Rendering;
model ParticleVertex "Camera-facing quad offsets and vertical coordinate in the six-image particle atlas"
  input Real x, y "Local corner in a unit quad";
  input Real layer "A negative image index requests a minimum angular size";
  input Real size(unit="m"), angle(unit="rad"), depth(unit="m"), projection;
  input Real v "Local texture coordinate";
  output Real right(unit="m"), up(unit="m"), atlasV;
protected
  Real diameter(unit="m");
equation
  diameter=noEvent(if layer<0 then max(size,depth*0.035/projection) else size);
  right=(cos(angle)*x-sin(angle)*y)*diameter;
  up=(sin(angle)*x+cos(angle)*y)*diameter;
  atlasV=(abs(layer)+v)/6;
end ParticleVertex;
