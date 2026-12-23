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
  function roadElevation "Use the Bates Street deck when it is reachable from this wheel"
    input Real wheel[3](each unit="m") "Wheel centre in local east, north and up";
    output Real height(unit="m");
  protected
    Real east, north, along, lateral, position, fraction, deck;
    Integer index, count;
  algorithm
    height:=elevation(wheel[1],wheel[2]);
    east:=wheel[1]-RoadDeckData.start[1];
    north:=wheel[2]-RoadDeckData.start[2];
    along:=east*RoadDeckData.direction[1]+north*RoadDeckData.direction[2];
    lateral:=north*RoadDeckData.direction[1]-east*RoadDeckData.direction[2];
    if noEvent(along>=0 and along<=RoadDeckData.distance and abs(lateral)<=RoadDeckData.halfWidth) then
      count:=size(RoadDeckData.elevation,1);
      position:=along/RoadDeckData.distance*(count-1);
      index:=min(count-1,integer(floor(position))+1);
      fraction:=position-(index-1);
      deck:=(1-fraction)*RoadDeckData.elevation[index]+fraction*RoadDeckData.elevation[index+1];
      // The road can step up onto a ramp but cannot take over a vehicle below the bridge.
      height:=noEvent(if deck<=wheel[3]+0.15 then max(deck,height) else height);
    end if;
  end roadElevation;
end Terrain;
