within RumPakStd.Worlds.PurdueAirport;
package Terrain "Terrain height shared between the simulator and the scenery"

  constant Real runwayEnds[2,2]=[600.1,597.8;592.5,605.7]
    "KLAF end elevations in feet MSL, ordered 10/28 and 05/23 (https://www.airnav.com/airport/KLAF)";

  function gradeRunways "Join both surveyed runway axes with a continuous pavement surface"
    input Real survey[:,:];
    input Real runways[2,5] "East, north, heading, length, width in runway order";
    input Real datum(unit="m");
    output Real grid[size(survey,1),size(survey,2)];
  protected
    constant Real feet=0.3048;
    Real base,slope,curvature,u,v,x,y,dx,dy,gap,alongGap,acrossGap,t,paved;
    Real lateral[2],grade[2],east[2],north[2];
    Real spacing=TerrainData.spacing;
    Integer rows=integer((TerrainData.north-TerrainData.south)/spacing);
    Integer columns=integer((TerrainData.east-TerrainData.west)/spacing);
    Integer row,column;
  algorithm
    grid:=survey;
    for k in 1:2 loop
      east[k]:=cos(runways[k,3]);
      north[k]:=sin(runways[k,3]);
    end for;
    // Linear along 10/28 and quadratic across it so the two axes meet without a step.
    base:=runwayEnds[1,1]*feet-datum;
    slope:=(runwayEnds[1,2]-runwayEnds[1,1])*feet/runways[1,4];
    for k in 1:2 loop
      dx:=runways[2,1]+(k-1)*runways[2,4]*east[2]-runways[1,1];
      dy:=runways[2,2]+(k-1)*runways[2,4]*north[2]-runways[1,2];
      u:=dx*east[1]+dy*north[1];
      lateral[k]:=dy*east[1]-dx*north[1];
      grade[k]:=(runwayEnds[2,k]*feet-datum-base-slope*u)/lateral[k];
    end for;
    curvature:=(grade[2]-grade[1])/(lateral[2]-lateral[1]);
    for j in 0:rows loop
      y:=TerrainData.south+j*spacing;
      row:=1+TerrainData.southCells+j;
      for i in 0:columns loop
        x:=TerrainData.west+i*spacing;
        column:=1+TerrainData.westCells+i;
        gap:=(sqrt(2)+1)*spacing;
        for k in 1:2 loop
          dx:=x-runways[k,1];
          dy:=y-runways[k,2];
          u:=dx*east[k]+dy*north[k];
          v:=dy*east[k]-dx*north[k];
          alongGap:=max(0,max(-u,u-runways[k,4]));
          acrossGap:=max(0,abs(v)-runways[k,5]/2);
          gap:=min(gap,sqrt(alongGap^2+acrossGap^2));
        end for;
        // Cover all intersecting triangles, then feather the next interval into the survey.
        if gap<(sqrt(2)+1)*spacing then
          t:=max(0,gap/spacing-sqrt(2));
          u:=(x-runways[1,1])*east[1]+(y-runways[1,2])*north[1];
          v:=(y-runways[1,2])*east[1]-(x-runways[1,1])*north[1];
          paved:=base+slope*u+v*(grade[1]+curvature*(v-lateral[1]));
          grid[row,column]:=floor(100*(paved+(survey[row,column]-paved)*t*t*(3-2*t))+0.5)/100;
        end if;
      end for;
    end for;
  end gradeRunways;

  constant Real gradedHeight[TerrainData.rows,TerrainData.columns]=
    gradeRunways(TerrainData.height,Layout.runways,Layout.elevation);

  function elevations "Read elevations across both the airport and its coarser surroundings"
    input Real points[:,3](each unit="m");
    output Real heights[size(points,1)](each unit="m");
  algorithm
    heights:=Rumoca.Collision.HeightField.elevations(points,gradedHeight,
      {TerrainData.west,TerrainData.south},fill(TerrainData.spacing,2),
      outerSpacing=fill(TerrainData.regionalSpacing,2),
      leading={TerrainData.westCells,TerrainData.southCells},
      cells={integer((TerrainData.east-TerrainData.west)/TerrainData.spacing),
        integer((TerrainData.north-TerrainData.south)/TerrainData.spacing)});
  end elevations;

  function elevation "Interpolate the shared grid using the mesh's triangle split"
    input Real east(unit="m"),north(unit="m");
    output Real height(unit="m");
  protected
    Real sample[1];
  algorithm
    sample:=elevations([east,north,0]);
    height:=sample[1];
  end elevation;

  function placeBuildings "Keep obstacle bases on the same triangles as the aircraft"
    input Real boxes[:,7];
    output Real placed[size(boxes,1),7];
  protected
    Real ground[size(boxes,1)];
  algorithm
    placed:=boxes;
    ground:=elevations(boxes[:,1:3]);
    for i in 1:size(boxes,1) loop
      placed[i,3]:=floor(1e5*(ground[i]+boxes[i,6])+0.5)/1e5;
    end for;
  end placeBuildings;

  constant Real buildings[size(Layout.buildings,1),7]=placeBuildings(Layout.buildings);

  function grassFraction "Soft ground outside surveyed runway pavement and approximate taxi strips"
    input Real point[3](each unit="m");
    output Real grass;
  protected
    Real along,across,heading,edge;
  algorithm
    grass:=1;
    for i in 1:2 loop
      heading:=Layout.runways[i,3];
      along:=(point[1]-Layout.runways[i,1])*cos(heading)+(point[2]-Layout.runways[i,2])*sin(heading);
      across:=-(point[1]-Layout.runways[i,1])*sin(heading)+(point[2]-Layout.runways[i,2])*cos(heading);
      edge:=max(abs(across)-Layout.runways[i,5]/2,
        max(-along-(if i==1 then 55 else 0),along-Layout.runways[i,4]-(if i==1 then 43 else 0)));
      if i==1 then
        edge:=min(edge,max(abs(across-88)-10,max(-along,along-2012)));
        edge:=min(edge,max(max(-across,across-88),
          min(min(abs(along-25),abs(along-120)),min(abs(along-720),min(abs(along-1240),abs(along-1960))))-9));
      else
        edge:=min(edge,max(abs(across-75)-8,max(-along,along-1200)));
      end if;
      grass:=min(grass,max(0,edge+0.5));
    end for;
    grass:=min(grass,max(0,max(abs(point[1]-335)-120,abs(point[2]-140)-95)+0.5));
  end grassFraction;
end Terrain;
