within RumPakStd.Worlds.IihrWaveBasin;
model World "Towing and self-propulsion trials with wavemaker, wall contact and a hull-following wake"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    nData=nHead+nGrid*nGrid,
    redeclare function air = stillAir,
    redeclare function water = stillWater,
    redeclare function terrain = floor,
    redeclare function surface = basinSurface);
  constant Integer nGrid=Rumoca.Marine.Environment.WakeSpectrum.n "Wake grid size";
  constant Integer nHead=23 "Entries of data before the wake grid";
  function basinSurface "The generated wave train, the regular wave and the ship's wake, at a point"
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  protected
    constant Integer n=Rumoca.Marine.Environment.WakeSpectrum.n;
  algorithm
    value := OnrTumblehome.Plant.waveTrain(data[8]-r[1],data[9],data[10],data[11],data[12],data[13],data[14],data[15])
      +data[16]*cos(data[17]*(r[1]*cos(data[18])+r[2]*sin(data[18]))-data[19]*t+data[20])
      +Rumoca.Marine.Environment.packedElevation(data,23,n,n,
        r[1]-data[22],r[2]-data[23],data[21]);
  end basinSurface;
  function stillAir "Indoor still air"
    extends Rumoca.Simulation.Core.Fields.VectorField;
  algorithm
    v := data[1:3];
  end stillAir;
  function stillWater "Quiescent basin mean current"
    extends Rumoca.Simulation.Core.Fields.VectorField;
  algorithm
    v := data[4:6];
  end stillWater;
  function floor "The basin floor"
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := data[7];
  end floor;
  parameter Real depth(unit="m",min=Modelica.Constants.small)=defaultDepth "Still-water depth for the ship, basin floor and wake";
  OnrTumblehome.Plant ship(basinContact=1,depth=depth);
  Rumoca.Marine.Environment.WakeSpectrum wake(dt=OnrTumblehome.Trial.wakeInterval,
    period=OnrTumblehome.Trial.wakePeriod,edgeDamping=OnrTumblehome.Trial.damping,depth=depth,
    east=ship.east,north=ship.north,heading=ship.heading,heel=ship.roll,pitch=ship.pitch,
    stations=ship.stations,beamHalf=ship.beamHalf,separation=0,volume={ship.immersedVolume,zeros(6)},
    currentEast=0,currentNorth=0,windEast=0,windNorth=0,seaAmplitude=0);
equation
  // data: still air (1-3), still water (4-6), floor (7), the wave train (8-15), the regular wave (16-20),
  // the wake's period and drift (21-23), then the wake grid row by row.
  data=cat(1,zeros(3),zeros(3),{-depth,
    ship.generatorX,ship.trainAge,ship.driveK,ship.driveOmega,ship.groupSpeed,ship.driveDuration,ship.rampTime,ship.trainAmplitude,
    ship.waveAmplitude,ship.waveNumber,ship.waveDirection,ship.waveOmega,ship.initialPhase,
    wake.period,wake.driftE,wake.driftN},
    {wake.height[div(k-1,nGrid)+1,mod(k-1,nGrid)+1] for k in 1:nGrid*nGrid});
  annotation(Documentation(info="<html><p>The world owns the test ship and wake grid. Surface height combines the wave train, regular wave and wake. The mean current is still. A second platform can sample those fields without driving the ship. The basin viewer runs the held ship trial.</p>
    <p>Example pairing for <a href=\"modelica://Rumoca.Simulation.Robotics.Scenario\">Scenario</a> in the <a href=\"modelica://RumPakStd.Worlds\">worlds guide</a> uses <a href=\"modelica://RumPakStd.Entities.Piccard.System\">Piccard.System</a> as PlatformType.</p></html>"));
end World;
