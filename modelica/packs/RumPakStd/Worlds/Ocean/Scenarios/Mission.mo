within RumPakStd.Worlds.Ocean.Scenarios;
partial model Mission "One sea and race course shared by the participating vehicles"
  parameter Integer nVehicles(min=0)=1;
  final parameter Integer nextId=race.buoyCapacity+3 "The primary vehicle owns id 0, then come course marks, launch and flag";
  Rumoca.Simulation.Systems.Render render(nEntities=nVehicles);
  parameter Real prevailingBearing=atan2(4,10);
  input Real seaClockOffset(start=0),omitWake(start=0),peerWake[4,38](each start=0),windAnchor[5](each start=0);
  input Real windSpeed(start=11),windBearing(start=prevailingBearing),seaState,epoch;
  input Real raceStart=0;
  input Real courseBuoyCount=0,courseLayout[9,2]=zeros(9,2);
  input Real courseLength=0,courseRoute[32,3]=zeros(32,3),courseFinish[2]={1,9};
  input Real useFleetCourse=0,fleetBuoys[8,10]=zeros(8,10),fleetCommittee[12]=zeros(12);
  Real focus[3] "Where the local vehicle is: the world's sea grid follows it, ENU [m]";
  Real committeeLoad[6] "The local vehicle's load on the committee launch";
  inner RumPakStd.Worlds.Ocean.FleetWater world(committeeAfloat=true,prevailingBearing=prevailingBearing,
    seaClockOffset=seaClockOffset,omitWake=omitWake,peerWake=peerWake,windAnchor=windAnchor,
    weatherWind=windSpeed*{cos(windBearing),sin(windBearing),0},seaState=seaState,epoch=epoch,
    focus=focus,windProbe=focus[1:2],hullHeading=0,hullHeel=0,hullPitch=0,
    hullBeam=zeros(7),hullSeparation=0,hullVolume=zeros(2,6));
  RumPakStd.Worlds.Ocean.Regatta race(useFleetCourse=useFleetCourse,fleetBuoys=fleetBuoys,fleetCommittee=fleetCommittee,
    courseBuoyCount=courseBuoyCount,courseLayout=courseLayout,courseLength=courseLength,
    courseRoute=courseRoute,courseFinish=courseFinish,
    mooringWind=windSpeed*{cos(windBearing),sin(windBearing)},mooringCurrent=world.boatWater.meanFlow[1:2],
    racerState=zeros(11),hullStations=zeros(7),hullWidths=zeros(7),hullOffset=0,seaClockOffset=seaClockOffset,
    swellK=world.swellK,swellBearing=world.swellBearing,swellOmega=world.swellOmega,landingReaction=committeeLoad,
    driftEast=world.waves.driftE,driftNorth=world.waves.driftN,
    tide=world.boatWater.tide,swellHeight=world.swell[1],windBearing=prevailingBearing,utc=epoch+time,raceStart=raceStart,
    east=focus[1],north=focus[2]);
end Mission;
