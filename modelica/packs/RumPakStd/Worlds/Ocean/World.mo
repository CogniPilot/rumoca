within RumPakStd.Worlds.Ocean;
model World "The shared sea, wind and swell around a focus point; it holds no vessel"
  import Heave=Rumoca.Marine.Harbor.LandingHeave;
  extends HarborAtmosphere(
    redeclare replaceable model Wind=Rumoca.Marine.Environment.WindProbe
      constrainedby Rumoca.Marine.Environment.WindAdvection,
    collision(final nMoving=9, final movingEntity=fill(1,9),final movingShape={i for i in 1:9}),
    nData=17+nGrid*nGrid,
    redeclare function water=localCurrent,
    redeclare function orbital=waveVelocity,
    redeclare function surface=seaLevel,
    redeclare function surfaceSamples=waveHeights);
  parameter Real currentExposure(min=0,max=1)=.35
    "Fraction of the open-sea drift felt in the sheltered harbor";
  extends Rumoca.Marine.Environment.SpectralSurface(
    boatWater(shelterFactor=currentExposure,seaClockOffset=seaClockOffset,seaState=seaState,pos=focus,
      windSpeed=windSpeed,windDirection=windBearing));
  function localCurrent "Water velocity at the focus, including the wave orbital velocity"
    extends Rumoca.Simulation.Core.Fields.VectorField;
  algorithm
    v:=data[4:6];
  end localCurrent;
  function waveVelocity "Separate the orbital motion from the background drift for through-water dynamics"
    extends Rumoca.Simulation.Core.Fields.VectorField;
  algorithm
    v:=data[size(data,1)-2:size(data,1)];
  end waveVelocity;
  function waveHeights "Free surface over one patch of the sea"
    extends Rumoca.Simulation.Core.Fields.ScalarSamples;
  algorithm
    for i in 1:size(points,1) loop
      values[i]:=seaLevel(points[i,:],t,data);
    end for;
    annotation(Inline=false);
  end waveHeights;
  function seaLevel "Tide, independent swell and incident wind sea at a sampling station"
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  protected
    constant Integer n=Rumoca.Marine.Environment.SpectralSea.N;
  algorithm
    value:=data[7]+data[8]*sin(data[9]+r[1]*data[10]+r[2]*data[11])
      +Rumoca.Marine.Environment.packedElevation(data,13,n,n,
        r[1],r[2],Rumoca.Marine.Environment.SpectralSea.length);
    value:=Harbor.jettySurface(r[1],r[2],value,data[7],data[12],t+data[13],data[14+n*n]);
  end seaLevel;
  input Real pontoonWake[3](each unit="m")=zeros(3) "Extra wave elevation from coupled hulls at landing stations";
  Real floatWater[3] "Sea level over the guided pontoon";
  Harbor.FloatingLanding landing(level=Heave.meanLevel(floatWater[1],floatWater[2],floatWater[3]));
equation
  connect(landing.collider,collision.moving);
  for i in 1:3 loop
    floatWater[i]=boatWater.tide+Harbor.exposure(Heave.stations[i,1],Heave.stations[i,2])*(
      swell[1]*sin(swell[2]+Heave.stations[i,1]*swell[3]+Heave.stations[i,2]*swell[4])
      +Rumoca.Marine.Environment.elevationAt(boatWater.tile,Heave.stations[i,1],Heave.stations[i,2],64)
      +pontoonWake[i]);
  end for;
  data=cat(1,wind.boatWind,boatWater.velocity,{boatWater.tide},swell,{windBearing,seaClockOffset},
    {boatWater.tile[div(k-1,nGrid)+1,mod(k-1,nGrid)+1] for k in 1:nGrid*nGrid},{landing.deck},boatWater.velocity-boatWater.meanCurrent);
  annotation(Documentation(info="<html><p>The world owns the harbor bed, jetty solids, sea elevation and the moving water grid. The vessel samples air and water at its sites. Standalone scenarios start with 10 knots of wind, sea state 0.45 and no hull or peer wakes. FleetWater adds radiation and peer wakes in coupled missions. Interpolation uses simulation time.</p>
    <p>Example pairing for <a href=\"modelica://Rumoca.Simulation.Robotics.Scenario\">Scenario</a> in the <a href=\"modelica://RumPakStd.Worlds\">worlds guide</a> uses <a href=\"modelica://RumPakStd.Entities.Hobie16.System\">Hobie16.System</a> as PlatformType.</p></html>"),
    missingInnerMessage="Ocean.World holds the fields its scenario sets: place this part in a RumPakStd.Worlds.Ocean.Scenarios model, which declares the inner world");
end World;
