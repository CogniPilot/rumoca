within Rumoca.Worlds.IihrWaveBasin;
model World "Towing and self-propulsion trials with wavemaker, wall contact and a hull-following wake"
  OnrTumblehome.Plant ship(basinContact=1);
  Rumoca.Marine.Environment.WakeSpectrum wake(dt=.04,period=12.8,edgeDamping=9,depth=ship.depth,
    east=ship.east,north=ship.north,heading=ship.heading,heel=ship.roll,pitch=ship.pitch,
    stations=ship.stations,beamHalf=ship.beamHalf,separation=0,volume={ship.immersedVolume,zeros(6)},
    currentEast=0,currentNorth=0,windEast=0,windNorth=0,seaAmplitude=0);
end World;
