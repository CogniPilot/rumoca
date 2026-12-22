within Rumoca.Worlds.Ocean;
model World "The shared sea, wind and swell around a focus point; it holds no vessel"
  extends Rumoca.Simulation.Robotics.EarthWorld(nObstacles=18,obstacles=Harbor.jetty());
  parameter Real prevailingBearing=atan2(4,10);
  parameter Real swellBearing=Rumoca.Marine.Environment.SpectralSea.swellBearing;
  parameter Real stations[7]={-2.520,-1.9,-.9,.15,1.12,1.95,2.520} "Hull stations of the local wake source [m]";
  parameter Boolean localHull=false "The local hull radiates its own wake into the wave grid";
  parameter Boolean separatePeerSurface=false "Keep peers' wakes in their own surface grid";
  input Real seaClockOffset "Shared incident sea time minus simulation time [s]";
  input Real omitWake,peerWake[4,38],windAnchor[5];
  input Real windSpeed,windBearing,seaState,epoch;
  input Real focus[3] "The point the sea grid and the wind follow, ENU [m]";
  input Real windProbe[2] "Where the wind's second sample is taken, ENU [m]";
  input Real hullHeading,hullHeel,hullPitch "Attitude of the local wake source [rad]";
  input Real hullBeam[7],hullSeparation,hullVolume[2,6] "Shape of the local wake source";
  Real swellK=Rumoca.Marine.Environment.SpectralSea.swellWaveNumber(seaState);
  Real swellOmega=sqrt(Rumoca.Marine.Wreck.g*swellK*tanh(swellK*boatWater.waterDepth));
  output Real shortWaves[12,4]=Rumoca.Marine.Environment.SpectralSea.shortWaves(
    time+seaClockOffset,windSpeed,boatWater.waterDepth);
  output Real swell[4] "Amplitude, phase at ENU origin, east and north wavevector";
  Rumoca.Marine.Environment.MarineWind wind(phaseOffset=seaClockOffset,advectionAnchor=windAnchor,
    meanEast=windSpeed*cos(windBearing),meanNorth=windSpeed*sin(windBearing),
    east=focus[1],north=focus[2],droneEast=windProbe[1],droneNorth=windProbe[2]);
  Rumoca.Marine.Wreck.Ocean boatWater(seaClockOffset=seaClockOffset,seaState=seaState,pos=focus,windSpeed=windSpeed,windDirection=windBearing);
  Rumoca.Marine.Environment.WakeSpectrum waves(edgeDamping=9,sharedDrift=true,localHull=localHull,separatePeerSurface=separatePeerSurface,
    omitWake=omitWake,peers=peerWake,seaClockOffset=seaClockOffset,
    east=focus[1],north=focus[2],heading=hullHeading,heel=hullHeel,pitch=hullPitch,
    stations=stations,beamHalf=hullBeam,separation=hullSeparation,volume=hullVolume,
    currentEast=boatWater.profile[1,2],currentNorth=boatWater.profile[1,3],
    windEast=0,windNorth=0,seaAmplitude=0);
  discrete output Real waterStamp(start=0,fixed=true);
  output Real waterFraction;
equation
  swell={Rumoca.Marine.Environment.SpectralSea.swellHeight(seaState),-swellOmega*(time+seaClockOffset),swellK*cos(swellBearing),swellK*sin(swellBearing)};
  when sample(0,.1) then
    waterStamp=time;
  end when;
  waterFraction=min(1,max(0,(time-waterStamp)/.1));
  annotation(missingInnerMessage="Ocean.World holds the fields its scenario sets: place this part in a Rumoca.Worlds.Ocean.Scenarios model, which declares the inner world");
end World;
