within RumPakStd.Worlds.Ocean;
model Whaler "A Boston Whaler 190 in the Ocean world: its hull wake, anchor and shore contact"
  extends Rumoca.Simulation.Robotics.Body;
  extends RumPakStd.Entities.BostonWhaler190.Plant(initialZ=-.01,flotationDatum=.21,
    stationSeaElevation=stationSea,propellerSeaElevation=propellerSea,
    waterVelocityENU=cat(1,world.boatWater.meanFlow[1:2],{0}),
    externalWrench=wrench+windage.wrench+cat(1,anchor.reaction,cross(anchorLeadArm,anchor.reaction)));
  outer RumPakStd.Worlds.Ocean.FleetWater world;
  input Real lowerAnchor(start=0) "Lower (1) or raise (0) the anchor";
  input Real omitWake(start=0) "Leave this hull's wake out of the shared sea";

  function elevation
    input Real tile[32,32],tide,swell[4],x,y;
    output Real sea;
  algorithm
    sea:=tide+Rumoca.Marine.Environment.seaHeight(tile,x,y)+swell[1]*sin(swell[2]+x*swell[3]+y*swell[4]);
  end elevation;

  Rumoca.Simulation.Robotics.ShellPort collider;

  output Real bowSources[14,6]=hullWake.sources,bowSpeed[2]=hullWake.velocity,bowFrame[4]=hullWake.frame;
  output Real sternFoamTrail[44,4]=hullWake.foam;
  output Real anchorGuide[2,3]=anchor.guide,anchorHolding[2]={anchor.embedment,anchor.tension};
  output Real anchorState[12]=cat(1,anchor.position,anchor.orientation,bowRollerPositionENU,{anchor.paid,anchor.grounded});
  output Real racerState[11]={1,yaw,roll,-pitch,z,
    velocityENU[1],velocityENU[2],yawRate,vertical,rollRate,-pitchRate};
  output Real stripVolume[2,6];
protected
  Real stripPoint[2,6,3],sternArea,sternDraft,propellerInduction;
  Rumoca.Marine.Environment.SurfaceHullWake hullWake(stations=hullStations,halfBeam=halfStripBeam,
    speed={surge-cos(yaw)*world.boatWater.meanFlow[1]-sin(yaw)*world.boatWater.meanFlow[2],
      sway+sin(yaw)*world.boatWater.meanFlow[1]-cos(yaw)*world.boatWater.meanFlow[2]},
    strips=world.waves.sourceStrips,pose=boatPose,drift={world.waves.driftE,world.waves.driftN},sternArea=sternArea,
    sternDraft=sternDraft,diskInduction=propellerInduction,surfaceAccess=max(0,cos(roll)),omitWake=omitWake);
  Real stationSea[4],propellerSea,anchorArm[3],anchorLeadArm[3],wrench[6];
  Rumoca.Marine.Environment.HullWindage windage(
    dragArea={2.1,5.2},center={-.42,0,.56},attitude=rotationBodyToENU,heading=yaw,
    wind={world.wind.localEast,world.wind.localNorth},velocity=velocityENU,
    omega=angularVelocityENU,waterLevel=world.boatWater.tide-z);
  Rumoca.Simulation.Systems.Collision.TerrainQuery anchorBed(
    nSites=2,sites={anchor.bowMount,anchor.position});
  Rumoca.Marine.Mooring.FairleadAnchor anchor(mountSeabed=anchorBed.height[1],anchorSeabed=anchorBed.height[2],
    mass=7,holdingForce=1800,breakoutForce=800,rodeBrakeLoad=3000,
    bowX=3.04,sternX=-2.91,halfBeam=1.215,gunwale=-.21,
    stowed={initialEast+3.04*cos(initialHeading),initialNorth+3.04*sin(initialHeading),1.045},
    lower=lowerAnchor,sea=world.boatWater.tide,bowMount=bowRollerPositionENU,
    bowVelocity=velocityENU+cross(angularVelocityENU,anchorArm),
    boatRotation=rotationBodyToENU,angularVelocity=angularVelocityENU,current=world.boatWater.meanFlow[1:2]);
equation
  rendered.pose.r=boatPose[1:3];
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.from_DCM(collider.rotation);
  rendered.nLinks=0;
  for i in 1:4 loop
    stationSea[i]=elevation(world.boatWater.tile,world.boatWater.tide,world.swell,
      stationSamplePointsENU[i,1],stationSamplePointsENU[i,2]);
  end for;
  for h in 1:2 loop
    for i in 1:6 loop
      stripPoint[h,i,:]=boatPose[1:3]+rotationBodyToENU*{stripX[i],(3-2*h)*.50,
        (if i<5 then -.12 else if i==5 then .05 else .35)};
      stripVolume[h,i]=noEvent(max(0,min(.44,elevation(world.boatWater.tile,world.boatWater.tide,world.swell,
        stripPoint[h,i,1],stripPoint[h,i,2])-stripPoint[h,i,3])))*.5*stripArea[i];
    end for;
  end for;
  sternArea=sum(stripVolume[:,1])/(hullStations[2]-hullStations[1]);
  sternDraft=sternArea/(halfStripBeam[1]+halfStripBeam[2]);
  propellerInduction=sqrt(max(0,engine[3])/(2*1025*Modelica.Constants.pi*propellerRadius^2));
  propellerSea=elevation(world.boatWater.tile,world.boatWater.tide,world.swell,propellerPositionENU[1],propellerPositionENU[2]);
  collider.position=boatPose[1:3];
  collider.rotation=rotationBodyToENU;
  collider.velocity=velocityENU;
  collider.spin=angularVelocityENU;
  wrench=collider.wrench;
  anchorArm=bowRollerPositionENU-boatPose[1:3];
  anchorLeadArm=anchor.guide[2,:]-boatPose[1:3];
end Whaler;
