within Rumoca.GNSS;
record ReflectingSurface "Finite radio reflector in a world's local ENU frame"
  Real corner[3](each unit="m");
  Real edgeU[3](each unit="m"),edgeV[3](each unit="m");
  Boolean triangular = false "A triangle uses corner, corner+edgeU and corner+edgeV";
  Real amplitude(min=0,max=1) = 0.35 "Relative field amplitude after one reflection";
  Real phaseShift(unit="rad") = Modelica.Constants.pi;
  final Real normal[3] = Rumoca.Collision.triangleUnitNormal({corner,corner+edgeU,corner+edgeV});
end ReflectingSurface;
