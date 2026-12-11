within Rumoca.GNSS;
function packSurface "Pack a validated facet into a row of the receiver's surface matrix"
  input ReflectingSurface face;
  output Real row[15];
algorithm
  assert(face.normal*face.normal > 0 and face.amplitude >= 0 and face.amplitude <= 1,
    "A radio facet needs non-collinear edges and an amplitude in [0,1]");
  row := cat(1,face.corner,face.edgeU,face.edgeV,face.normal,
    {face.amplitude,face.phaseShift,if face.triangular then 1.0 else 0.0});
end packSurface;
