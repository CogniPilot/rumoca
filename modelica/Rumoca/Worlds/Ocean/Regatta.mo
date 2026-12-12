within Rumoca.Worlds.Ocean;
model Regatta "The race course System: committee, marks and racers, on the Ocean world's sampled surface grids"
  extends Rumoca.Marine.Sailing.RegattaBase(redeclare discrete input Real wakeTile[64,64],
    redeclare discrete input Real hullWaveTile[64,64],
    redeclare discrete input Real backgroundTile[32,32]);
  outer Rumoca.Worlds.Ocean.World world;
equation
  when sample(0,world.waves.dt) then
    wakeTile=world.waves.height;
    hullWaveTile=world.waves.wakeHeight;
  end when;
  // The world's water column computes its spectral tile every 0.2 s.
  when sample(0,.2) then
    backgroundTile=world.boatWater.tile;
  end when;
end Regatta;
