within RumPakStd.Tests;
model IndianaWorldFields "Sample the Wabash channel, dry farm and survey boundary through each world's field functions"
  RumPakStd.Worlds.Outdoor.McAllisterPark.World park(currentENU={0,-1,0});
  RumPakStd.Worlds.Outdoor.Farm.World farm(windENU={1,2,3});
  parameter Real parkSites[4,3]={{-420,0,-3},{-420,0,10},{-420,0,-8},{0,0,0}};
  parameter Real farmSites[3,3]={{-45,-101,2},{-900,900,0},{-825,825,0}};
  Real parkTerrain[4], parkSurface[4], parkWater[4,3];
  Real farmTerrain[3], farmSurface[3], farmAir[3,3];
equation
  for i in 1:4 loop
    parkTerrain[i]=park.terrain(parkSites[i,:],time,park.data);
    parkSurface[i]=park.surface(parkSites[i,:],time,park.data);
    parkWater[i,:]=park.water(parkSites[i,:],time,park.data);
  end for;
  for i in 1:3 loop
    farmTerrain[i]=farm.terrain(farmSites[i,:],time,farm.data);
    farmSurface[i]=farm.surface(farmSites[i,:],time,farm.data);
    farmAir[i,:]=farm.air(farmSites[i,:],time,farm.data);
  end for;
  assert(abs(parkTerrain[1]+5.61)<1e-5 and abs(parkSurface[1]+2.06)<1e-5,
    "Wabash bed and water level must share the survey datum");
  assert(parkWater[1,2]==-1 and parkWater[2,2]==0 and parkWater[3,2]==0
    and parkWater[4,2]==0 and parkSurface[4]==parkTerrain[4],
    "Only submerged stations inside the channel receive river current");
  assert(abs(farmTerrain[1]-0.068)<1e-5 and farmTerrain[2]==farmTerrain[3],
    "Farm elevations must interpolate the survey triangles and clamp at the survey edge");
  for i in 1:3 loop
    // The farm has no water field: a system reading it stops by name (the audit row), so it is not sampled here.
    assert(farmSurface[i]==farmTerrain[i] and sum(abs(farmAir[i,:]-{1,2,3}))==0, "Dry farm sites expose wind and ground");
  end for;
end IndianaWorldFields;
