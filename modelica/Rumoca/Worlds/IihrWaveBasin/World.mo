within Rumoca.Worlds.IihrWaveBasin;
model World "Towing and self-propulsion trials with wavemaker, wall contact and a hull-following wake"
  extends Rumoca.Simulation.PartialEnvironment;
  OnrTumblehome.Plant ship(basinContact=1);
  Rumoca.Marine.Environment.WakeSpectrum wake(dt=.04,period=12.8,edgeDamping=9,depth=ship.depth,
    east=ship.east,north=ship.north,heading=ship.heading,heel=ship.roll,pitch=ship.pitch,
    stations=ship.stations,beamHalf=ship.beamHalf,separation=0,volume={ship.immersedVolume,zeros(6)},
    currentEast=0,currentNorth=0,windEast=0,windNorth=0,seaAmplitude=0);
equation
  for i in 1:nSites loop
    terrain[i]=-ship.depth;
    air[i,:]=zeros(3);
    water[i,:]=zeros(3) "Quiescent basin mean current";
    surface[i]=OnrTumblehome.Plant.waveTrain(ship.generatorX-sites[i,1],ship.trainAge,
      ship.driveK,ship.driveOmega,ship.groupSpeed,ship.driveDuration,ship.rampTime,ship.trainAmplitude)
      +ship.waveAmplitude*cos(ship.waveNumber*(sites[i,1]*cos(ship.waveDirection)
      +sites[i,2]*sin(ship.waveDirection))-ship.waveOmega*time+ship.initialPhase)
      +Rumoca.Marine.Environment.elevationAt(wake.height,sites[i,1]-wake.driftE,sites[i,2]-wake.driftN,wake.period);
  end for;
end World;
