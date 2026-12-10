within Rumoca.Worlds.City;
package Layout "Dimensions of the downtown junction in the local ENU frame"
  constant Real laneWidth(unit="m")=3 "Width of each travel lane";
  constant Real junctionHalfSpan(unit="m")=9 "Distance to the end of the central junction mesh";
  constant Real avenueHalfSpan(unit="m")=63 "East-west avenue extent from the junction center";
  constant Real sideStreetHalfSpan(unit="m")=45 "North-south cross-street extent from the junction center";
  constant Real roadElevation(unit="m")=0 "Elevation of the road surface";
  constant Real sidewalkRise(unit="m")=0.15 "Height of the visual curbs above the road";
end Layout;
