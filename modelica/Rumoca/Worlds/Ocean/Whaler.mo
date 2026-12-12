within Rumoca.Worlds.Ocean;
model Whaler "A Boston Whaler 190 in the Ocean world: its hull wake, anchor and shore contact"
  extends Rumoca.Systems.Powerboat.BostonWhaler190.Plant(initialZ=-.01,flotationDatum=.21,
    stationSeaElevation=stationSea,propellerSeaElevation=propellerSea,
    waterVelocityENU=cat(1,world.boatWater.meanFlow[1:2],{0}),
    externalWrench=wrench+cat(1,anchor.reaction,cross(anchorLeadArm,anchor.reaction)));
  outer Rumoca.Worlds.Ocean.World world;
  input Real lowerAnchor(start=0) "Lower (1) or raise (0) the anchor";
  input Real omitWake(start=0) "Leave this hull's wake out of the shared sea";
  final parameter Real hullStations[7]={-2.91,-2.15,-1.04,.12,1.25,2.23,2.98};
  final parameter Real halfStripBeam[7]={.45,.56,.60,.60,.54,.37,.015};
  final parameter Real stripX[6]={.5*(hullStations[i]+hullStations[i+1]) for i in 1:6};
  final parameter Real stripArea[6]={(hullStations[i+1]-hullStations[i])*(halfStripBeam[i]+halfStripBeam[i+1]) for i in 1:6};
  Real stripVolume[2,6],stripPoint[2,6,3],sternArea,sternDraft,propellerInduction;
  Rumoca.Marine.Environment.SurfaceHullWake hullWake(stations=hullStations,halfBeam=halfStripBeam,
    speed={surge-cos(yaw)*world.boatWater.meanFlow[1]-sin(yaw)*world.boatWater.meanFlow[2],
      sway+sin(yaw)*world.boatWater.meanFlow[1]-cos(yaw)*world.boatWater.meanFlow[2]},
    strips=world.waves.sourceStrips,pose=boatPose,drift={world.waves.driftE,world.waves.driftN},sternArea=sternArea,
    sternDraft=sternDraft,diskInduction=propellerInduction,surfaceAccess=max(0,cos(roll)),omitWake=omitWake);
  final parameter Real hull[42,3]=Rumoca.Marine.Sailing.Shore.committeeVertices();
  final parameter Integer hullFaces[80,3]=Rumoca.Marine.Sailing.Shore.committeeFaces();
  Real stationSea[4],propellerSea,anchorArm[3],anchorLeadArm[3],wrench[6];
  Rumoca.Worlds.Ocean.Harbor.CruiserAnchor anchor(mass=7,holdingForce=1800,breakoutForce=800,rodeBrakeLoad=3000,
    bowX=3.04,sternX=-2.91,halfBeam=1.215,gunwale=-.21,
    stowed={initialEast+3.04*cos(initialHeading),initialNorth+3.04*sin(initialHeading),1.045},
    lower=lowerAnchor,sea=world.boatWater.tide,bowMount=bowRollerPositionENU,
    bowVelocity=velocityENU+cross(angularVelocityENU,anchorArm),
    boatRotation=rotationBodyToENU,angularVelocity=angularVelocityENU,current=world.boatWater.meanFlow[1:2]);

  function elevation
    input Real tile[32,32],tide,swell[4],x,y;
    output Real sea;
  algorithm
    sea:=tide+Rumoca.Marine.Wreck.Perception.seaHeight(tile,x,y)+swell[1]*sin(swell[2]+x*swell[3]+y*swell[4]);
  end elevation;

  function groundLoad
    input Real pose[3],rotation[3,3],velocity[3],spin[3],vertices[42,3];
    output Real load[6];
  protected
    Real r[3],contact[5];
    Boolean candidates[46];
    Real upper,lowest;
  algorithm
    load:=zeros(6);
    lowest:=pose[3]-3*abs(rotation[3,1])-1.22*abs(rotation[3,2])-.49;
    if Rumoca.Marine.Sailing.Shore.clearOfShore(pose[1],pose[2],lowest,3.3) then return;end if;
    (candidates,upper):=Rumoca.Marine.Sailing.Shore.rockCandidates(pose,3.3);
    upper:=max(upper,Rumoca.Marine.Sailing.Shore.sandHeightUpperBound(pose[1],pose[2],3.3));
    for i in 1:42 loop
      r:=rotation*vertices[i,:];
      if pose[3]+r[3]<=upper then
        contact:=Rumoca.Marine.Sailing.Shore.skinContact(pose+r,1,0,velocity+cross(spin,r),280,candidates=candidates);
        load:=load+cat(1,contact[1:3],cross(r,contact[1:3]));
      end if;
    end for;
  end groundLoad;

equation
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
  wrench=noEvent(groundLoad(boatPose[1:3],rotationBodyToENU,velocityENU,angularVelocityENU,hull));
  anchorArm=bowRollerPositionENU-boatPose[1:3];
  anchorLeadArm=anchor.guide[2,:]-boatPose[1:3];
end Whaler;
