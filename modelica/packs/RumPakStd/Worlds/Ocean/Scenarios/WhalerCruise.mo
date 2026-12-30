within RumPakStd.Worlds.Ocean.Scenarios;
model WhalerCruise "Boston Whaler under helm control in the harbor"
  extends Mission(race(bowSites=[1.39,.72,-.28;1.39,-.72,-.28],racerState=boat.racerState,
    hullStations=boat.hullStations,hullWidths=2*boat.halfStripBeam),world(localHull=true,hullHeading=boat.boatPose[6],hullHeel=boat.boatPose[4],hullPitch=boat.boatPose[5],
    stations=boat.hullStations,hullBeam=boat.halfStripBeam,hullSeparation=.50,hullVolume=boat.stripVolume));
  Rumoca.Simulation.Systems.ShellContacts hull(final sites=boat.contactSites);
  output Real bowSources[14,6]=boat.bowSources,bowSpeed[2]=boat.bowSpeed,bowFrame[4]=boat.bowFrame;
  output Real sternFoamTrail[44,4]=boat.sternFoamTrail;
  output Real buoyancyLoads[4,6]=boat.buoyancyLoads,propulsorLoads[1,6]=boat.propulsorLoads;
  output Real inertiaState[7]=boat.inertiaState;
  parameter Real initialEast=3,initialNorth=-15,initialHeading=1.5;
  parameter Real mass=1256,waterplaneArea=7.6,shaftPower=112000;
  parameter Real initialRoll=0,initialPitch=0,initialBilgeLitres=0;

  input Real throttleLever(start=0),helmLever(start=0),lowerAnchor(start=0),bilgePump(start=0);
  output Real boatPose[6]=boat.boatPose,engine[4]=boat.engine;
  output Real starterRemaining=boat.starterRemaining,engineIdleTime=boat.engineIdleTime;
  output Real engineOffAfter=boat.engineOffAfter,engineRunning=boat.engineRunning;
  output Real fuelState[6]=boat.fuelState,bilgeState[4]=boat.bilgeState;
  output Real anchorState[12]=boat.anchorState,anchorHolding[2]=boat.anchorHolding,anchorGuide[2,3]=boat.anchorGuide;
  output Real propellerWetFraction=boat.propellerWetFraction,propellerDepth=boat.propellerDepth;
  output Real contactHull[42,3]=boat.hull;
  output Integer contactFaces[80,3]=boat.hullFaces;
  RumPakStd.Worlds.Ocean.Whaler boat(id=0,meshId=1,mass=mass,waterplaneArea=waterplaneArea,shaftPower=shaftPower,
    initialEast=initialEast,initialNorth=initialNorth,initialHeading=initialHeading,
    initialRoll=initialRoll,initialPitch=initialPitch,initialBilgeLitres=initialBilgeLitres,
    throttleLever=throttleLever,helmLever=helmLever,bilgePump=bilgePump,lowerAnchor=lowerAnchor,omitWake=omitWake);
equation
  connect(boat.collider,hull.frame);
  connect(boat.rendered,render.entities[1]);
  focus=boat.boatPose[1:3];
  committeeLoad=zeros(6);
end WhalerCruise;
