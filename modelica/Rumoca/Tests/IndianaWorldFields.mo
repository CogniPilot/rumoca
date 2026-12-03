within Rumoca.Tests;
model IndianaWorldFields "Sample the Wabash channel, dry farm and survey boundary through the world interface"
  Rumoca.Worlds.McAllisterPark.World park(nSites=4, currentENU={0,-1,0},
    sites={{-420,0,-3},{-420,0,10},{-420,0,-8},{0,0,0}});
  Rumoca.Worlds.Farm.World farm(nSites=3, windENU={1,2,3},
    sites={{-45,-101,2},{-900,900,0},{-825,825,0}});
equation
  assert(abs(park.terrain[1]+5.61)<1e-5 and abs(park.surface[1]+2.06)<1e-5,
    "Wabash bed and water level must share the survey datum");
  assert(park.water[1,2]==-1 and park.water[2,2]==0 and park.water[3,2]==0
    and park.water[4,2]==0 and park.surface[4]==park.terrain[4],
    "Only submerged stations inside the channel receive river current");
  assert(abs(farm.terrain[1]-0.068)<1e-5 and farm.terrain[2]==farm.terrain[3],
    "Farm elevations must interpolate the survey triangles and clamp at the survey edge");
  for i in 1:farm.nSites loop
    assert(farm.surface[i]==farm.terrain[i] and sum(abs(farm.water[i,:]))==0
      and sum(abs(farm.air[i,:]-{1,2,3}))==0, "Dry farm sites expose wind and ground");
  end for;
end IndianaWorldFields;
