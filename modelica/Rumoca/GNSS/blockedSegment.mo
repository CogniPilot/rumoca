within Rumoca.GNSS;
function blockedSegment "Test a segment against opaque map surfaces"
  input Real startPoint[3](each unit="m"),endPoint[3](each unit="m");
  input Real surfaces[:,15] "World facade rows issued by packSurface";
  input Integer exempt = 0 "Reflection surface that owns this segment's endpoint";
  output Boolean blocked;
protected
  Real point[3];
algorithm
  blocked := false;
  for i in 1:size(surfaces,1) loop
    if not blocked and i <> exempt then
      (blocked,point) := surfaceIntersection(startPoint,endPoint,surfaces[i,:]);
    end if;
  end for;
end blockedSegment;
