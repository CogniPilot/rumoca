within Rumoca.Vision.AprilTags;
function QuadrilateralMap "Map the unit square to an image quadrilateral"
  input Real corners[4,2] "Top left, top right, bottom right, bottom left";
  output Real H[3,3] "Homogeneous map of (u,v,1)";
  output Boolean valid;
protected
  Real a[2], b[2], diagonal[2];
  Real g, h, determinant;
algorithm
  a := corners[2,:] - corners[3,:];
  b := corners[4,:] - corners[3,:];
  diagonal := corners[1,:] - corners[2,:] + corners[3,:] - corners[4,:];
  determinant := a[1]*b[2] - b[1]*a[2];
  H := zeros(3,3);
  valid := false;
  if abs(determinant) > 1e-12 then
    g := (diagonal[1]*b[2] - diagonal[2]*b[1])/determinant;
    h := (a[1]*diagonal[2] - a[2]*diagonal[1])/determinant;
    if min(1+g, min(1+h, 1+g+h)) > 1e-6 then
      H[1:2,1] := corners[2,:]*(1+g) - corners[1,:];
      H[1:2,2] := corners[4,:]*(1+h) - corners[1,:];
      H[1:2,3] := corners[1,:];
      H[3,:] := {g,h,1};
      valid := true;
    end if;
  end if;
end QuadrilateralMap;
