within RumPakStd.Worlds.Outdoor.Ocean;
model IslandSurface "Immutable island heightfield samples for the Ocean scene"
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
end IslandSurface;
