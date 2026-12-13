within Rumoca.Worlds.Ocean;
partial model OceanMission "Sea, wind and anchored race course for one local vehicle"
  parameter Real prevailingBearing=atan2(4,10);
  parameter Real swellBearing=Rumoca.Marine.Environment.SpectralSea.swellBearing;
  Real swellK=Rumoca.Marine.Environment.SpectralSea.swellWaveNumber(seaState);
  Real swellOmega=sqrt(Rumoca.Marine.Wreck.g*swellK*tanh(swellK*boatWater.waterDepth));
  input Real seaClockOffset(start=0),omitWake(start=0),peerWake[4,38](each start=0),windAnchor[5](each start=0);
  input Real windSpeed(start=11),windBearing(start=prevailingBearing),seaState,epoch;
  input Real raceStart=0;
  input Real courseBuoyCount=0,courseLayout[9,2]=zeros(9,2);
  input Real courseLength=0,courseRoute[32,3]=zeros(32,3),courseFinish[2]={1,9};
  input Real useFleetCourse=0,fleetBuoys[8,10]=zeros(8,10),fleetCommittee[12]=zeros(12);
  Real focus[3],committeeLoad[6];
  output Real swell[4] "Amplitude, phase at ENU origin, east and north wavevector";
  Rumoca.Marine.Environment.MarineWind wind(phaseOffset=seaClockOffset,advectionAnchor=windAnchor,
    meanEast=windSpeed*cos(windBearing),meanNorth=windSpeed*sin(windBearing),
    east=focus[1],north=focus[2],droneEast=focus[1],droneNorth=focus[2]);
  inner Rumoca.Marine.Wreck.Ocean boatWater(seaClockOffset=seaClockOffset,seaState=seaState,pos=focus,windSpeed=windSpeed,windDirection=windBearing);
  inner Rumoca.Marine.Environment.WakeSpectrum waves(sharedDrift=true,localHull=false,omitWake=omitWake,peers=peerWake,seaClockOffset=seaClockOffset,
    east=focus[1],north=focus[2],heading=0,heel=0,pitch=0,
    stations={-2.520,-1.9,-.9,.15,1.12,1.95,2.520},
    beamHalf=zeros(7),separation=0,volume=zeros(2,6),
    currentEast=boatWater.profile[1,2],currentNorth=boatWater.profile[1,3],
    windEast=0,windNorth=0,seaAmplitude=0);
  Rumoca.Marine.Sailing.SharedRegatta race(useFleetCourse=useFleetCourse,fleetBuoys=fleetBuoys,fleetCommittee=fleetCommittee,
    courseBuoyCount=courseBuoyCount,courseLayout=courseLayout,courseLength=courseLength,
    courseRoute=courseRoute,courseFinish=courseFinish,
    mooringWind=windSpeed*{cos(windBearing),sin(windBearing)},mooringCurrent=boatWater.meanFlow[1:2],racerState=zeros(11),hullStations=zeros(7),hullWidths=zeros(7),hullOffset=0,seaClockOffset=seaClockOffset,swellK=swellK,swellBearing=swellBearing,swellOmega=swellOmega,landingReaction=committeeLoad,
    driftEast=waves.driftE,driftNorth=waves.driftN,
    tide=boatWater.tide,swellHeight=swell[1],windBearing=prevailingBearing,utc=epoch+time,raceStart=raceStart,
    east=focus[1],north=focus[2]);
  discrete output Real waterStamp(start=0,fixed=true);
  output Real waterFraction;
equation
  swell={Rumoca.Marine.Environment.SpectralSea.swellHeight(seaState),-swellOmega*(time+seaClockOffset),swellK*cos(swellBearing),swellK*sin(swellBearing)};
  when sample(0,.1) then
    waterStamp=time;
  end when;
  waterFraction=min(1,max(0,(time-waterStamp)/.1));
end OceanMission;
