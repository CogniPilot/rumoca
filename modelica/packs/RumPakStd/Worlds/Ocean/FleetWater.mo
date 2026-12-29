within RumPakStd.Worlds.Ocean;
model FleetWater "Add radiated and peer wakes for missions with coupled hull sources"
  import Heave=Rumoca.Marine.Harbor.LandingHeave;
  extends World(redeclare model Wind=Rumoca.Marine.Environment.MarineWind,
    pontoonWake={Rumoca.Marine.Environment.elevationAt(
      waves.height,Heave.stations[i,1]-waves.driftE,Heave.stations[i,2]-waves.driftN,waves.period) for i in 1:3});
  parameter Real stations[7]={-2.520,-1.9,-.9,.15,1.12,1.95,2.520} "Hull stations of the local wake source [m]";
  parameter Boolean localHull=false "The local hull radiates its own wake into the wave grid";
  parameter Boolean separatePeerSurface=false "Keep peers' wakes in their own surface grid";
  input Real omitWake=0,peerWake[4,38]=zeros(4,38);
  input Real epoch=0;
  input Real hullHeading=0,hullHeel=0,hullPitch=0 "Attitude of the local wake source [rad]";
  input Real hullBeam[7]=zeros(7),hullSeparation=0,hullVolume[2,6]=zeros(2,6) "Shape of the local wake source";
  Rumoca.Marine.Environment.WakeSpectrum waves(edgeDamping=9,sharedDrift=true,localHull=localHull,separatePeerSurface=separatePeerSurface,
    omitWake=omitWake,peers=peerWake,seaClockOffset=seaClockOffset,
    east=focus[1],north=focus[2],heading=hullHeading,heel=hullHeel,pitch=hullPitch,
    stations=stations,beamHalf=hullBeam,separation=hullSeparation,volume=hullVolume,
    currentEast=boatWater.meanCurrent[1],currentNorth=boatWater.meanCurrent[2],
    windEast=0,windNorth=0,seaAmplitude=0);
end FleetWater;
