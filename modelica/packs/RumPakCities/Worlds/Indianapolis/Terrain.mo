within RumPakCities.Worlds.Indianapolis;
package Terrain "Ground in local grid-aligned east, north, and up metres"
  function elevation "Interpolate the two triangles of a surveyed terrain cell"
    input Real east(unit="m"), north(unit="m");
    output Real height(unit="m");
  protected
    Real x,y,u,v,a,b,c,d;
    Integer i,j;
    Real grid[TerrainData.rows,TerrainData.columns]=TerrainData.height;
  algorithm
    x:=min(TerrainData.columns-1,max(0,(east-TerrainData.west)/TerrainData.spacing));
    y:=min(TerrainData.rows-1,max(0,(north-TerrainData.south)/TerrainData.spacing));
    i:=min(TerrainData.columns-1,integer(floor(x))+1);
    j:=min(TerrainData.rows-1,integer(floor(y))+1);
    u:=x-(i-1);
    v:=y-(j-1);
    a:=grid[j,i];
    b:=grid[j,i+1];
    c:=grid[j+1,i];
    d:=grid[j+1,i+1];
    height:=if u+v<=1 then a+u*(b-a)+v*(c-a) else d+(1-u)*(c-d)+(1-v)*(b-d);
  end elevation;
  function roadElevation "Highest reachable ground or road beneath a wheel"
    input Real wheel[3](each unit="m") "Wheel centre in local east, north and up";
    output Real height(unit="m");
  protected
    Real planes[size(RoadDeckData.planes,1),9]=RoadDeckData.planes;
    Integer starts[size(RoadDeckData.starts,1)]=RoadDeckData.starts;
    Integer indices[size(RoadDeckData.indices,1)]=RoadDeckData.indices;
    Real east, north, u, v, deck;
    Integer col, row, cell, candidate, face;
  algorithm
    height:=elevation(wheel[1],wheel[2]);
    col:=integer(floor((wheel[1]-RoadDeckData.west)/RoadDeckData.spacing))+1;
    row:=integer(floor((wheel[2]-RoadDeckData.south)/RoadDeckData.spacing))+1;
    if noEvent(col>=1 and col<=RoadDeckData.columns and row>=1 and row<=RoadDeckData.rows) then
      cell:=col+(row-1)*RoadDeckData.columns;
      for offset in 0:RoadDeckData.maxFaces-1 loop
        candidate:=starts[cell]+offset;
        if candidate>=starts[cell+1] then
          break;
        end if;
        face:=indices[candidate];
        east:=wheel[1]-planes[face,1];
        north:=wheel[2]-planes[face,2];
        u:=planes[face,4]*east+planes[face,5]*north;
        v:=planes[face,6]*east+planes[face,7]*north;
        if noEvent(u>=-1e-7 and v>=-1e-7 and u+v<=1.0000001) then
          deck:=planes[face,3]+u*planes[face,8]+v*planes[face,9];
          // Only decks reachable from the wheel can take over from the current elevation.
          height:=noEvent(if deck<=wheel[3]+0.15 then max(height,deck) else height);
        end if;
      end for;
    end if;
  end roadElevation;
end Terrain;
