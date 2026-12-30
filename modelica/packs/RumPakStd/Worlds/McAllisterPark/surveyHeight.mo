within RumPakStd.Worlds.McAllisterPark;
function surveyHeight "Interpolate the 5 m bare-earth elevation grid in local ENU"
  input Real east(unit="m"),north(unit="m");
  output Real up(unit="m");
protected
  Real heights[1];
algorithm
  heights:=surveyHeights([east,north,0]);
  up:=heights[1];
end surveyHeight;
