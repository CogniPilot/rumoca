within RumPakStd.Systems;
partial model SailingSystem "Single-site wind, sea, default commands and rendered pose for a sailing plant"
  extends Rumoca.Simulation.Robotics.WindWaterSystem(final nSites=1,
    spawn(positionENU={-8,-7,0},heading=Modelica.Constants.pi/2+2.1));
  replaceable model Vessel = Rumoca.Marine.Sailing.Sailboat constrainedby Rumoca.Marine.Sailing.Sailboat;
  Vessel plant(launchEast=spawn.positionENU[1],launchNorth=spawn.positionENU[2],
    launchHeading=spawn.yawENU,launchHeight=spawn.positionENU[3]+.2,
    windEast=air[1,1],windNorth=air[1,2],currentEast=water[1,1],currentNorth=water[1,2],
    waveHeight=surface[1],waveRoll=0,wavePitch=0,orbitalEast=0,orbitalNorth=0,orbitalUp=water[1,3],
    useSectionWater=0,sectionWater=zeros(2,6),previousWater=zeros(2,6),waterStamp=0,
    manualHelm=0,rudderInput=0,trimInput=0,vangInput=.5,downhaulInput=0,swellAmplitude=0,
    reachTrial=0,deckManual=0,mainCarInput=0,jibCarInput=0,jibTrimInput=0,
    ballastManual=0,ballastCmdX=0,ballastCmdY=0,traffic=zeros(4,9),droneLoad=zeros(6),refinedSectionWater=zeros(2,plant.hydroPanelCount),previousRefinedSectionWater=zeros(2,plant.hydroPanelCount),raceGoal=zeros(3),outhaulInput=.65,manualJibAssist=1,
    wakeEast=0,wakeNorth=0,wakeYaw=0);
equation
  sites[1,:]={plant.east,plant.north,plant.heave};
  // The Rendered pose: the hull origin, and the hull's own body-to-ENU rotation (the one
  // Sailboat.frameToWorld builds). Its body axes are already forward, left and up, with
  // heading counterclockwise from east.
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.from_DCM(transpose(
    Rumoca.MultiBodyLie.Frames.axisRotationT(1,plant.heel)*Rumoca.MultiBodyLie.Frames.axisRotationT(2,plant.pitch)
    *Rumoca.MultiBodyLie.Frames.axisRotationT(3,plant.heading)));
end SailingSystem;
