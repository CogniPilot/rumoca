within Rumoca.Worlds.Ocean;
model Regatta "The race course System: committee, marks and racers, on the Ocean world's sampled surface grids"
  extends Rumoca.Marine.Sailing.RegattaBase(windSea=world.shortWaves,windSeaBearing=world.windBearing,
    localAir=courseWind[:,1:2],
    redeclare discrete Real wakeTile[64,64],
    redeclare discrete Real hullWaveTile[64,64],
    redeclare discrete Real backgroundTile[32,32]);
  outer Rumoca.Worlds.Ocean.World world;
  discrete Real courseWind[buoyCapacity+1,3](each start=0,each fixed=true);
equation
  when sample(0,world.wind.dt) then
    courseWind={Rumoca.Marine.Environment.MarineWind.sampleWind(world.wind.field,
        mooringPoint[i,1],mooringPoint[i,2],world.wind.period) for i in 1:buoyCapacity+1};
  end when;
  when sample(0,world.waves.dt) then
    wakeTile=world.waves.height;
    hullWaveTile=world.waves.wakeHeight;
  end when;
  // The world's water column computes its spectral tile every 0.2 s.
  when sample(0,.2) then
    backgroundTile=world.boatWater.tile;
  end when;
end Regatta;
