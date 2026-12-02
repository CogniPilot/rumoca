within Robotics.Planning.DubinsPolynomial;
function nominalCurvature "Signed curvature of a nominal Dubins segment"
  input Robotics.Planning.Dubins.PathType pathType;
  input Integer segmentIndex(min=1, max=3);
  input Real turnRadius;
  output Real curvature;
protected
  Robotics.Planning.Dubins.SegmentType kind;
algorithm
  assert(turnRadius > 0.0, "Dubins turn radius must be positive");
  kind := Robotics.Planning.Dubins.segmentType(pathType, segmentIndex);
  curvature := if kind == Robotics.Planning.Dubins.SegmentType.left then 1.0 / turnRadius
    else if kind == Robotics.Planning.Dubins.SegmentType.right then -1.0 / turnRadius
    else 0.0;
end nominalCurvature;
