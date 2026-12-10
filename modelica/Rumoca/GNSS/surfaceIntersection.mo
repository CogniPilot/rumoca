within Rumoca.GNSS;
function surfaceIntersection "Intersect the interior of a finite segment with a plane facet"
  input Real startPoint[3](each unit="m"),endPoint[3](each unit="m");
  input Real face[15] "A row issued by packSurface";
  output Boolean hit;
  output Real point[3](each unit="m");
protected
  Real segment[3],relative[3],edgeU[3],edgeV[3];
  Real length,denominator,fraction;
  Real uu,uv,vv,du,dv,determinant,u,v;
algorithm
  hit := false;
  point := zeros(3);
  segment := endPoint-startPoint;
  length := sqrt(segment*segment);
  denominator := segment*face[10:12];
  if abs(denominator) <= 1e-12*length then
    return;
  end if;
  fraction := ((face[1:3]-startPoint)*face[10:12])/denominator;
  if fraction*length <= 1e-5 or (1-fraction)*length <= 1e-5 then
    return;
  end if;
  relative := (startPoint-face[1:3])+fraction*segment;
  edgeU := face[4:6];
  edgeV := face[7:9];
  uu := edgeU*edgeU;
  uv := edgeU*edgeV;
  vv := edgeV*edgeV;
  du := edgeU*relative;
  dv := edgeV*relative;
  determinant := uu*vv-uv*uv;
  u := (vv*du-uv*dv)/determinant;
  v := (uu*dv-uv*du)/determinant;
  hit := u >= -1e-10 and v >= -1e-10 and
    (if face[15] > 0 then u+v <= 1+1e-10 else u <= 1+1e-10 and v <= 1+1e-10);
  point := if hit then face[1:3]+relative else zeros(3);
end surfaceIntersection;
