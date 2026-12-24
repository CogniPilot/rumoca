within RumPakStd.Entities.Hobie16;
model System "World-coupled Hobie16"
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=1);
  parameter Rumoca.Marine.Sailing.Fidelity fidelity=Rumoca.Marine.Sailing.Fidelity.Detailed
    "Default for the rig fidelity switches";
  parameter Boolean rigidStays=fidelity==Rumoca.Marine.Sailing.Fidelity.Simplified
    "Use straight fixed stays and omit wire loads and halyard adjustment";
  parameter Boolean fixedSheets=fidelity==Rumoca.Marine.Sailing.Fidelity.Simplified
    "Use commanded sail angles and omit elastic sheet and traveler dynamics";
  parameter Boolean rigidMast=fidelity==Rumoca.Marine.Sailing.Fidelity.Simplified
    "Omit mast bending while retaining rotation at the step";
  Real air[nSites,3]={world.air(sites[i,:],time,worldData) for i in 1:nSites} "Air velocity at each site [m/s]";
  Real water[nSites,3]={world.water(sites[i,:],time,worldData) for i in 1:nSites} "Water velocity at each site [m/s]";
  Real surface[nSites]={world.surface(sites[i,:],time,worldData) for i in 1:nSites} "Free-surface height at each site [m]";
  extends Rumoca.Simulation.Robotics.Body;
  Plant plant(fidelity=fidelity,rigidStays=rigidStays,fixedSheets=fixedSheets,rigidMast=rigidMast,
    windEast=air[1,1],windNorth=air[1,2],currentEast=water[1,1],currentNorth=water[1,2],
    waveHeight=surface[1],waveRoll=0,wavePitch=0,orbitalEast=0,orbitalNorth=0,orbitalUp=water[1,3],
    useSectionWater=0,sectionWater=zeros(2,6),previousWater=zeros(2,6),waterStamp=0,
    manualHelm=0,rudderInput=0,trimInput=0,vangInput=.5,downhaulInput=0,swellAmplitude=0,
    reachTrial=0,deckManual=0,mainCarInput=0,jibCarInput=0,jibTrimInput=0,
    ballastManual=0,ballastCmdX=0,ballastCmdY=0,traffic=zeros(4,9),droneLoad=zeros(6),refinedSectionWater=zeros(2,plant.hydroPanelCount),previousRefinedSectionWater=zeros(2,plant.hydroPanelCount),raceGoal=zeros(3),outhaulInput=.65,manualJibAssist=1,
    wakeEast=0,wakeNorth=0,wakeYaw=0);
equation
  sites[1,:]={plant.east,plant.north,plant.heave};
  // As for the PilothouseSloop (same Sailboat): the hull's own body-to-ENU rotation, whose
  // axes are already forward, left and up with heading counterclockwise from east.
  rendered.pose.r={plant.east,plant.north,plant.heave};
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.from_DCM(transpose(
    Rumoca.MultiBodyLie.Frames.axisRotationT(1,plant.heel)*Rumoca.MultiBodyLie.Frames.axisRotationT(2,plant.pitch)
    *Rumoca.MultiBodyLie.Frames.axisRotationT(3,plant.heading)));
  rendered.nLinks=0;
end System;
