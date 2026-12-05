within Rumoca.Vision.AprilTags;
function EstimatePose "Estimate metric pose of a square tag in a calibrated pinhole camera"
  input Real corners[4,2] "Canonical black border corners";
  input Real intrinsics[4] "fx, fy, cx, cy, using the same pixel coordinate convention";
  input Real sideLength(unit="m") "Black border outside width";
  output Real rotation[3,3] "Tag axes in camera frame, x right, y down, z forward";
  output Real translation[3](each unit="m") "Tag centre in camera coordinates";
  output Real error(unit="1") "Root mean squared reprojection error in pixels";
  output Boolean valid;
protected
  constant Real unitCorners[4,2]={{0,0},{1,0},{1,1},{0,1}};
  Real normalized[4,2], H[3,3], u[3], v[3], first, second, factor, point[3], delta[2];
  Boolean mapped;
algorithm
  rotation := identity(3);
  translation := zeros(3);
  error := 0;
  valid := false;
  if min(intrinsics[1],intrinsics[2])<=0 or sideLength<=0 then
    return;
  end if;
  for i in 1:4 loop
    normalized[i,:] := {(corners[i,1]-intrinsics[3])/intrinsics[1],
      (corners[i,2]-intrinsics[4])/intrinsics[2]};
  end for;
  (H,mapped) := QuadrilateralMap(normalized);
  first := sqrt(H[:,1]*H[:,1]);
  second := sqrt(H[:,2]*H[:,2]);
  if not mapped or min(first,second)<=1e-12 then
    return;
  end if;
  factor := 2*sideLength/(first+second);
  u := H[:,1]/first;
  v := H[:,2]-(H[:,2]*u)*u;
  second := sqrt(v*v);
  if second<=1e-12 then
    return;
  end if;
  v := v/second;
  rotation[:,1] := u;
  rotation[:,2] := v;
  rotation[:,3] := cross(u,v);
  translation := factor*(H[:,3]+0.5*(H[:,1]+H[:,2]));
  for i in 1:4 loop
    point := translation+sideLength*((unitCorners[i,1]-0.5)*u+(unitCorners[i,2]-0.5)*v);
    if point[3]<=0 then
      return;
    end if;
    delta := {intrinsics[1]*point[1]/point[3]+intrinsics[3]-corners[i,1],
      intrinsics[2]*point[2]/point[3]+intrinsics[4]-corners[i,2]};
    error := error+delta*delta;
  end for;
  error := sqrt(error/4);
  valid := true;
end EstimatePose;
