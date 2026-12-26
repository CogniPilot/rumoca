within RumPakStd.Worlds.PurdueAirport;
package Terrain "Terrain height shared between the simulator and the scenery"
  function cellCoordinate "Map an axis coordinate to a fractional grid index"
    input Real position(unit="m");
    input Real coreStart(unit="m"),coreEnd(unit="m");
    input Integer leadingCells;
    output Real index;
  algorithm
    index:=leadingCells
      + (min(coreEnd,max(coreStart,position))-coreStart)/TerrainData.spacing
      + (min(0,position-coreStart)+max(0,position-coreEnd))/TerrainData.regionalSpacing;
  end cellCoordinate;

  function elevations "Sample the shared terrain grid once for a batch of ENU points"
    input Real points[:,3](each unit="m");
    output Real heights[size(points,1)](each unit="m");
  protected
    Real x,y,u,v,a,b,c,d;
    Integer i,j;
    Real grid[TerrainData.rows,TerrainData.columns]=TerrainData.height;
  algorithm
    for k in 1:size(points,1) loop
      x:=min(TerrainData.columns-1,max(0,cellCoordinate(points[k,1],TerrainData.west,TerrainData.east,TerrainData.westCells)));
      y:=min(TerrainData.rows-1,max(0,cellCoordinate(points[k,2],TerrainData.south,TerrainData.north,TerrainData.southCells)));
      i:=min(TerrainData.columns-1,integer(floor(x))+1);
      j:=min(TerrainData.rows-1,integer(floor(y))+1);
      u:=x-(i-1);
      v:=y-(j-1);
      a:=grid[j,i];
      b:=grid[j,i+1];
      c:=grid[j+1,i];
      d:=grid[j+1,i+1];
      heights[k]:=if u+v<=1 then a+u*(b-a)+v*(c-a) else d+(1-u)*(c-d)+(1-v)*(b-d);
    end for;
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
