within RumPakStd.Worlds.City;
package Layout "Dimensions of the downtown junction in the local ENU frame"
  constant Real laneWidth(unit="m")=3 "Width of each travel lane";
  constant Real junctionHalfSpan(unit="m")=9 "Distance to the end of the central junction mesh";
  constant Real avenueHalfSpan(unit="m")=63 "East-west avenue extent from the junction center";
  constant Real sideStreetHalfSpan(unit="m")=45 "North-south cross-street extent from the junction center";
  constant Real roadElevation(unit="m")=0 "Elevation of the road surface";
  constant Real sidewalkRise(unit="m")=0.15 "Height of the curbs and sidewalks above the road";
  constant Real curbOffset(unit="m")=6 "Curb line from each street centerline: two lanes";
  constant Real frontageOffset(unit="m")=9 "Building frontage from each street centerline";
  constant Real wallHeight(unit="m")=30 "Height of the solid block walls used for collision";
  // The sign table works around a compiler gap: a unary minus over a compound expression in a
  // package-constant array element is left unresolved. Write the signs inline once that is fixed.
  constant Real blockSign[4,2]={{-1,-1},{1,-1},{1,1},{-1,1}} "East and north sign of each block's quadrant";
  constant Real blocks[4,7]={
    {blockSign[1,1]*(frontageOffset+avenueHalfSpan)/2, blockSign[1,2]*(frontageOffset+sideStreetHalfSpan)/2,
      roadElevation+sidewalkRise+wallHeight/2, (avenueHalfSpan-frontageOffset)/2, (sideStreetHalfSpan-frontageOffset)/2, wallHeight/2, 0},
    {blockSign[2,1]*(frontageOffset+avenueHalfSpan)/2, blockSign[2,2]*(frontageOffset+sideStreetHalfSpan)/2,
      roadElevation+sidewalkRise+wallHeight/2, (avenueHalfSpan-frontageOffset)/2, (sideStreetHalfSpan-frontageOffset)/2, wallHeight/2, 0},
    {blockSign[3,1]*(frontageOffset+avenueHalfSpan)/2, blockSign[3,2]*(frontageOffset+sideStreetHalfSpan)/2,
      roadElevation+sidewalkRise+wallHeight/2, (avenueHalfSpan-frontageOffset)/2, (sideStreetHalfSpan-frontageOffset)/2, wallHeight/2, 0},
    {blockSign[4,1]*(frontageOffset+avenueHalfSpan)/2, blockSign[4,2]*(frontageOffset+sideStreetHalfSpan)/2,
      roadElevation+sidewalkRise+wallHeight/2, (avenueHalfSpan-frontageOffset)/2, (sideStreetHalfSpan-frontageOffset)/2, wallHeight/2, 0}}
    "The four city blocks behind the frontage as solid boxes: centre, half extents, yaw";

  function elevation "Ground elevation: the road, or the raised sidewalk and blocks beyond each curb"
    input Real east(unit="m"), north(unit="m");
    output Real height(unit="m");
  algorithm
    height := if abs(east) >= curbOffset and abs(north) >= curbOffset then roadElevation + sidewalkRise else roadElevation;
  end elevation;
  annotation(Documentation(info="<html>
<p>The origin is the centre of two crossing streets. Each has two 3 m lanes on either
side of its centreline.
<a href=\"modelica://RumPakStd.Worlds.City.Layout.elevation\">elevation</a> returns the
road height until both absolute coordinates reach the curb offset of 6 m.</p>
<p>At east 6 m and north 0 m the ground is at road level, 0 m. At east 6 m and north 6 m
the sidewalk starts at 0.15 m.</p>
</html>"));
end Layout;
