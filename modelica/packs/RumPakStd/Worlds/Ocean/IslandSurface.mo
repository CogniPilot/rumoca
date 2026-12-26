within RumPakStd.Worlds.Ocean;
model IslandSurface "Immutable island survey and static collision placements for the Ocean scene"
  import Shore = Rumoca.Marine.Sailing.Shore;
  input Real east=0 "East of the survey origin, metres";
  input Real north=0 "North of the survey origin, metres";
  output Real centerEast=Shore.islandCenter[1];
  output Real centerNorth=Shore.islandCenter[2];
  output Real width=2*Shore.surveyHalfWidth;
  output Real height=2*Shore.surveyHalfHeight;
  output Real stepEast=Shore.stepEast;
  output Real stepNorth=Shore.stepNorth;
  output Real elevation=Shore.terrain(east,north);
  output Integer boulderCount=size(Shore.rocks,1);
  output Real boulders[size(Shore.rocks,1),13]=Shore.rocks
    "ENU center, bounding radius and row-major inverse linear transform";
end IslandSurface;
