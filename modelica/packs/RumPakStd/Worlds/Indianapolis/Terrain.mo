within RumPakStd.Worlds.Indianapolis;
package Terrain "Ground in local grid-aligned east, north, and up metres"
  function elevation "Interpolate the two triangles of a surveyed terrain cell"
    input Real east(unit="m"), north(unit="m");
    output Real height(unit="m");
  protected
    Real x,y,u,v,a,b,c,d;
    Integer i,j;
  algorithm
    x:=min(TerrainData.count-1,max(0,(east-TerrainData.west)/TerrainData.spacing));
    y:=min(TerrainData.count-1,max(0,(north-TerrainData.south)/TerrainData.spacing));
    i:=min(TerrainData.count-1,integer(floor(x))+1);
    j:=min(TerrainData.count-1,integer(floor(y))+1);
    u:=x-(i-1);
    v:=y-(j-1);
    a:=TerrainData.height[j,i];
    b:=TerrainData.height[j,i+1];
    c:=TerrainData.height[j+1,i];
    d:=TerrainData.height[j+1,i+1];
    height:=if u+v<=1 then a+u*(b-a)+v*(c-a) else d+(1-u)*(c-d)+(1-v)*(b-d);
  end elevation;
end Terrain;
