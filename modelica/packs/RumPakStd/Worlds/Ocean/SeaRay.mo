within RumPakStd.Worlds.Ocean;
model SeaRay "A 2025 Sea Ray Sundancer 320 with twin sterndrives in the Ocean world: hull, wake, lift, anchor and contact"
  outer RumPakStd.Worlds.Ocean.World world;
  input Real omitWake(start=0) "Leave this hull's wake out of the shared sea";
  Real focus[3] "The cruiser's origin, ENU [m]";
  input Real raceLoad[6] "The race's load on the cruiser (racers alongside), ENU";
  input Real committeeVessel[9] "The committee launch as a scene vessel row: active, east, north, deck state and pose";
  input Real committeeTilt[2] "The committee launch's roll and pitch";
  // Brochure displacement is 6,890 kg water-ready, including both drives.
  parameter Real referenceMass=6890;
  final parameter Real stripOffset=.65;
  parameter Real cruiserStations[7]={-3.74,-2.77,-1.54,-.15,1.34,3.12,5.48};
  parameter Real halfStripBeam[7]={.61,.75,.80,.80,.71,.57,.012};
  parameter Real displacementFraction[6]={.15,.20,.23,.21,.15,.06};
  final parameter Real cruiserContactVertices[96,3]=Rumoca.Marine.Sailing.Shore.cruiserVertices();
  final parameter Integer cruiserContactFaces[188,3]=Rumoca.Marine.Sailing.Shore.pontoonFaces();
  final parameter Real cabinContactVertices[38,3]=Rumoca.Marine.Sailing.Shore.cruiserCabinVertices();
  final parameter Integer cabinContactFaces[46,3]=Rumoca.Marine.Sailing.Shore.cruiserCabinFaces();
  final parameter Real cruiserShellVertices[134,3]=cat(1,cruiserContactVertices,cabinContactVertices);
  final parameter Integer cruiserShellFaces[234,3]=cat(1,cruiserContactFaces,cabinContactFaces+fill(96,46,3));
  final parameter Real wakeInterval=.1;
  final parameter Real contactSites[368,4]=contactQuadrature(cruiserShellVertices,cruiserShellFaces);
  final parameter Real stripArea[6]={(cruiserStations[j+1]-cruiserStations[j])*(halfStripBeam[j]+halfStripBeam[j+1]) for j in 1:6};
  final parameter Real stripX[6]={.5*(cruiserStations[j]+cruiserStations[j+1]) for j in 1:6};
  final parameter Real floatX=sum(stripArea.*stripX)/sum(stripArea);
  parameter Real addedHeaveMass=4800,rollInertia=11500,pitchInertia=65000 "Estimated wet inertias in kg and kg.m2";
  parameter Real initialEast=3,initialNorth=-15,initialHeading=1.5;
  Real stripVolume[2,6],stripForce[2,6],immersion[2,6],stripEast[2,6],stripNorth[2,6],stripZ[2,6];
  discrete Real panelSea[2,6](each start=0,each fixed=true),previousSea[2,6](each start=0,each fixed=true);
  Real rollRate(start=0,fixed=true),pitchRate(start=0,fixed=true);
  Real panelSignal;
  // Keel depths at the six strip midpoints of the 21 degree V bottom.
  // Effective pressure coefficients are fitted estimates, aft to bow.
  parameter Real keelDepth[6]={.60,.70,.75,.735,.59,.25};
  parameter Real pressureCoefficient[6]={.005,.013,.058,.32,.56,.15};
  Real wetSpan[2,6],bottomPressure,waterContact,entrySpeed;
  Real exitSpeed[2,6] "Section rise relative to swell orbital motion [m/s]";
  output Real planingLift[2,6] "Vertical reaction on each wetted half strip [N]";
  output Real dynamicSupport "Fraction of weight carried by the running bottom";
  Rumoca.Marine.Environment.SurfaceHullWake hullWake(stations=cruiserStations,halfBeam=halfStripBeam,speed={surge,sway},
    strips=world.waves.sourceStrips,pose=boatPose,drift={world.waves.driftE,world.waves.driftN},sternArea=sternArea,
    sternDraft=sternDraft,diskInduction=propulsion.diskInduction,surfaceAccess=1-submergedDrag,omitWake=omitWake);
  output Real bowSources[14,6]=hullWake.sources,bowSpeed[2]=hullWake.velocity,bowFrame[4]=hullWake.frame;
  discrete output Real bowProfile[2,25,4](each start=0,each fixed=true);
  output Real sternFoamTrail[44,4]=hullWake.foam;
  Real sternArea,sternDraft;
  input Real throttleLever(start=0) "Astern -1 through neutral to ahead 1";
  input Real helmLever(start=0) "Positive port helm";
  input Real driveMode(start=0) "Linked, opposing screws, joystick";
  input Real autoTabs(start=1),tabCommand[2](each start=0);
  input Real startEncounter(start=0);
  input Real lowerAnchor(start=0),wiperSwitch(start=0);
  input Real peerSubs[9,14](each start=0) "Nearby free-swimming Piccard poses and twists";
  discrete output Real peerHullWrench[6](each start=0,each fixed=true);
  input Real droneLandingLoad[6]=zeros(6) "Force and moment on the cruiser from a landed drone in ENU";
  output Real landingDeck[12] "Cruiser ENU deck pose and twist, with bow-up pitch";
  Real landingMoment[3],deckLoad[6];
  parameter Real initialHoistLevel(min=0,max=1)=1 "Hoist stroke at launch, stowed inboard by default";
  input Real sternLiftGoal(start=1) "Commanded stroke end, 0 lowered or 1 raised";
  input Real sternLiftOccupied(start=0) "Owner-confirmed Piccard aboard";
  output Real sternLiftState[2] "Fraction of stroke and rate per second";
  output Real sternLiftPose[15] "ENU rider position, velocity, forward, up and angular velocity";
  discrete output Real sternLiftBottomPose[15](each start=0,each fixed=true) "Last completed downstroke endpoint pose and twist in ENU";
  output Real sternLiftWrench[6] "External force and moment on the cruiser from the carried Piccard, ENU";
  parameter Real liftFormCd(min=0)=1.2, liftForkExposure(min=0,max=1)=.70
    "Estimated bluff-member drag coefficient and fore-aft wake shielding of the four tines";
  final parameter Integer liftKinematics=Rumoca.Marine.Harbor.PortLift.kinematics;
  final parameter Real liftHydroGeometry[Rumoca.Marine.Harbor.PortLift.count,15]=Rumoca.Marine.Harbor.PortLift.restGeometry();
  discrete output Real liftWaterWrench[6](each start=0,each fixed=true) "Bare lift hydrodynamic force and torque about cruiser origin, ENU";
  Real liftPhase,liftOrbitalSpeed,liftWaterVelocity[3];
  final parameter Real liftTravelSeconds=Rumoca.Marine.Harbor.PortLift.cycleSeconds;
  Real hoistGeometry[8],tipArm[3],tip[3],tipVelocity[3],cradleArm[3],cradleEye[3],cradleVelocity[3];
  Real hookEye[3],hookVelocity[3] "Current ENU position and velocity of the magnet face";
  discrete Real hoistState[14](each start=0,each fixed=true) "Hook position/velocity, force on tip, force on cradle, tension and seated flag";
  output Real sternHoistCable[8] "Boom tip XYZ, dynamic hook XYZ, winch payout [m], axial tension [N]";
  output Real sternHoistSeated "Piccard resting secured on the aft deck cradle";
  discrete Real liftLevel(start=initialHoistLevel,fixed=true),lastLiftSample(start=0,fixed=true);
  discrete Real liftSea(start=0,fixed=true),priorLiftSea(start=0,fixed=true);
  Real liftWaterline,liftRate,liftRotation[3,3],liftNormal[3],liftForward[3],liftOmega[3],carrierVelocity[3];
  Rumoca.Marine.Environment.HullWindage windage(
    dragArea={4.8,12.6},center={.32,0,.94},attitude=liftRotation,heading=yaw,
    wind={world.wind.localEast,world.wind.localNorth},velocity=carrierVelocity,
    omega=liftOmega,waterLevel=world.boatWater.tide-z);
  output Real anchorGuide[2,3]=anchor.guide;
  output Real anchorState[12] "Anchor position, quaternion, bow roller position, line paid and grounded";
  input Real bilgePump(start=0);
  output Real bilgeState[4]=encounter.bilgeState;
  output Real wiperAngle "Sweep angle from park [rad]";
  discrete Real wiperPhase(start=0,fixed=true);
  Real animalMoment[3] "Animal torque in the yaw-aligned vessel axes";
  Real bowRollerArm[3],bowRoller[3],anchorMoment[3],anchorForce[3];
  output Real anchorHolding[2] "Fluke embedment fraction and rode tension [N]";
  RumPakStd.Worlds.Ocean.Harbor.CruiserAnchor anchor(bowX=5.51,sternX=-4.53,halfBeam=1.615,gunwale=-.53,stowed={initialEast+5.51*cos(initialHeading),initialNorth+5.51*sin(initialHeading),1.38},
    lower=lowerAnchor,sea=world.boatWater.tide,bowMount=bowRoller,boatRotation=yawRotation*rotation,
    angularVelocity=yawRotation*spin,
    bowVelocity={der(east),der(north),vertical}+cross(yawRotation*spin,bowRollerArm),
    current=world.boatWater.profile[1,2:3]);
  input Real encounterTargets[RumPakStd.Worlds.Ocean.BreakwaterEncounter.targetCount,7]=zeros(RumPakStd.Worlds.Ocean.BreakwaterEncounter.targetCount,7);
  RumPakStd.Worlds.Ocean.BreakwaterEncounter encounter(step=fleetContacts.contactPeriod,bilgePump=bilgePump,hullVertices=cruiserContactVertices,hullFaces=cruiserContactFaces,
    cabinVertices=cabinContactVertices,cabinFaces=cabinContactFaces,activate=startEncounter,tide=world.boatWater.tide,boat=boatPose,
    vesselVelocity={der(east),der(north),vertical},angularVelocity=yawRotation*spin,
    vesselMass=wetMass,rimSurface=rimSurface,panelSurface=damageSurface,targets=encounterTargets);
  output Real encounterShark[10],structuralImpact[8],hullIntegrity[6],flooding[6,5],damagePanels[6,3],
    encounterHealth[RumPakStd.Worlds.Ocean.BreakwaterEncounter.targetCount,2],boatDamage[3];
  Real rimSurface[2,3],damageSurface[6],yawRotation[3,3],damageMoment[3],wetMass,submergedDrag;
  input Real traffic[4,9](each start=0) "Peer surface vessel states";
  input Real trafficTilt[4,2]=zeros(4,2),npcTilt[5,2]=zeros(5,2);
  input Real npcVessels[5,9]=zeros(5,9);
  Real east(start=initialEast,fixed=true),north(start=initialNorth,fixed=true),yaw(start=initialHeading,fixed=true);
  Real surge(start=0,fixed=true),yawRate(start=0,fixed=true),shaftRPM;
  Real pitch(start=0,fixed=true),roll(start=0,fixed=true),z(start=0),vertical(start=0,fixed=true);
  input Real swimmerWater[15](each start=0) "Local swimmer-wave elevations at twelve hull panels, centre elevation, forward and port slopes";
  input Real animalJoints[10,4]=zeros(10,4);
  input Real animalTraffic[10,9](each start=0);
  input Real animals[2,6](each start=0);
  output Real animalWrench[6]=fleetContacts.animalWrench;
  Real thrust,sway(start=0,fixed=true);
  Real rotation[3,3],spin[3];
  output Real boatPose[6],engine[4] "ENU pose; shaft rpm, through-water speed, thrust, rudder angle";
  parameter Real engineOffAfter=10 "Neutral time before the starter is required again [s]";
  parameter Real engineCrankTime=1 "Starter engagement time [s]";
  output Real engineIdleTime=powerplant.idleTime;
  output Real starterRemaining=powerplant.starterRemaining "Starter time left [s]";
  final parameter Real fuelCapacity=598,fuelCenter[3]={-1.42,0,-.27};
  Rumoca.Marine.Powerboats.EngineFuelSystem powerplant(capacity=fuelCapacity,tankCenter=fuelCenter,idleFuelRate=6,fullFuelRate=204.4,
    engineOffAfter=engineOffAfter,engineCrankTime=engineCrankTime,throttleLever=controls.demand);
  output Real fuelState[6]=powerplant.fuelState,engineRunning=powerplant.engineRunning;
  output Real inertiaState[7]={wetMass,rollInertia,pitchInertia,34000,floatX,0,0};
  Real fuelMassChange,fuelMoment[3];
  Real tabDepth[2],tabArm[2,3],sternWave[2];
  output Real driveState[9] "Port/stbd shaft rpm, steering radians, tab degrees, twist availability, sway and yaw rate";
  Rumoca.Marine.Powerboats.CruiserManeuvering controls(
    aheadLimit=shaftRpmAhead,asternLimit=shaftRpmAstern,shaftPower=propulsion.shaftPower,
    throttle=throttleLever,helm=helmLever,mode=driveMode,automatic=autoTabs,manual=tabCommand,
    surge=surge,sway=sway,yawRate=yawRate,roll=roll,pitch=pitch,depth=tabDepth,mass=wetMass,
    enabled=if encounter.waterMass>1650 then 0 else powerplant.engineRunning);
  parameter Real shaftRpmAhead=2900,shaftRpmAstern=1100 "Governed shaft speed limits [rev/min]";
  Real driveForce[3](each unit="N"),driveMoment[3](each unit="N.m");
  RumPakStd.Worlds.Ocean.Harbor.TwinSterndrive propulsion(shaftPower=261000,rpm=if starterRemaining>1e-8 then 0 else shaftRPM,
    differentialRPM=if starterRemaining>1e-8 then 0 else .5*(controls.shafts[1]-controls.shafts[2]),
    localWave=sternWave,toe=controls.toe,helm=controls.steer,surge=surge,focus=focus,yaw=yaw,rotation=rotation,tile=world.boatWater.tile,tide=world.boatWater.tide,swell=world.swell);
  output Real propellerWetFraction=propulsion.wetFraction;
  output Real driveGeometry[5]={propulsion.diameter,propulsion.halfSpacing,propulsion.transomX,propulsion.shaftZ,.37};
  output Real propulsorLoads[2,6]=propulsion.loads;
  output Real peerForce[3],peerContact[4];
  output Real sceneForce[3],sceneContact[6],committeeReaction[3];
  discrete output Real shoreWrench[6](each start=0,each fixed=true) "Terrain force and moment in level heading axes";
  function panelElevations "Incident sea elevations at the buoyancy strips"
    input Real tile[32,32],east[2,6],north[2,6],tide;
    output Real elevations[2,6];
  algorithm
    for h in 1:2 loop
      for j in 1:6 loop
        elevations[h,j]:=tide+Rumoca.Marine.Environment.seaHeight(tile,east[h,j],north[h,j]);
      end for;
    end for;
  end panelElevations;
  function immersedVolume "Displacement falls to zero at the same keel as the pressure footprint"
    input Real designVolume,waterplane,immersion,draft;
    output Real volume;
  algorithm
    // Match both the design displacement and waterplane slope at zero heave.
    volume:=noEvent(if immersion<=-draft then 0 else if immersion<0 then
      designVolume*max(0,1+immersion/draft)^(waterplane*draft/designVolume)
      else min(2.5*designVolume,designVolume+waterplane*immersion));
  end immersedVolume;
  function contactQuadrature "Unique triangle vertices and centroids with summed tributary damping"
    input Real vertices[:,3];
    input Integer faces[:,3];
    output Real sites[size(vertices,1)+size(faces,1),4];
  protected
    Real a[3],b[3],c[3],area[3],weight;
    Integer centroid;
  algorithm
    sites:=zeros(size(vertices,1)+size(faces,1),4);
    sites[1:size(vertices,1),1:3]:=vertices;
    for face in 1:size(faces,1) loop
      a:=vertices[faces[face,1],:];b:=vertices[faces[face,2],:];c:=vertices[faces[face,3],:];
      area:=cross(b-a,c-a);weight:=75*sqrt(area*area);
      centroid:=size(vertices,1)+face;
      sites[centroid,:]:=cat(1,(a+b+c)/3,{weight});
      // All terms in skinContact's force law scale linearly with damping.
      for corner in 1:3 loop
        sites[faces[face,corner],4]:=sites[faces[face,corner],4]+weight;
      end for;
    end for;
  end contactQuadrature;
  Rumoca.Simulation.Robotics.ShellPort collider;
  Rumoca.Marine.Sailing.FleetCollision fleetContacts(kind=2,contactPeriod=Rumoca.Simulation.Systems.contactTick,
    pose={east,north,yaw,der(east),der(north),yawRate,z},
    tilt={roll,pitch},traffic=traffic,trafficTilt=trafficTilt,sceneTraffic=cat(1,npcVessels,{committeeVessel}),
    sceneTilt=cat(1,npcTilt,{committeeTilt}),collisionRank=0,
    wildlifeLength=9.22,wildlifeHalfWidth=1.615,wildlifeDraft=.58,wildlifeMass=referenceMass,
    animals=animals,animalTraffic=animalTraffic,animalJoints=animalJoints);
  function chineSheets
    input Real speed,support,verticalSpeed[2,6],crossWind;
    output Real profile[2,25,4];
  algorithm
    for side in 1:2 loop
      profile[side,:,:]:=Rumoca.Marine.Environment.BowWavePatch.sheetProfile(speed,
        min(6,speed*(.14+.045*min(1,1.4*support))+max(0,-min(verticalSpeed[side,:]))),
        (3-2*side)*crossWind,false);
    end for;
  end chineSheets;
initial equation
  z=world.boatWater.tide;
equation
  when sample(0,.1) then
    bowProfile=chineSheets(max(0,surge),dynamicSupport,exitSpeed,
      -sin(boatPose[6])*world.wind.localEast+cos(boatPose[6])*world.wind.localNorth-sway);
  end when;
  focus={east,north,z};
  // Use forward dynamic pressure only. Incidence changes with bow-up
  // trim (negative pitch). The resistance curve already includes form drag.
  bottomPressure=.5*1025*max(0,surge)^2*noEvent(max(0,min(1.35,1-1.4*pitch)))*(1-submergedDrag);
  // At small trim the local incidence falls as the bottom rises away
  // from the flow. Allow for the mean entry angle of the warped forebody.
  entrySpeed=max(.5,max(0,surge)*(.055-sin(pitch)));
  // Fade out entrained water inertia and hull damping on exit. Use the
  // fully wet coefficients down to a quarter of the design waterplane area.
  waterContact=noEvent(min(1,2*sum(stripArea[j]*(wetSpan[1,j]+wetSpan[2,j]) for j in 1:6)/sum(stripArea)));
  dynamicSupport=sum(planingLift)/(wetMass*9.80665);
  panelSignal=sum(abs(swimmerWater[j]) for j in 1:12);
  for h in 1:2 loop
    for j in 1:6 loop
      stripEast[h,j]=east+cos(yaw)*stripX[j]*cos(pitch)-sin(yaw)*(3-2*h)*stripOffset*cos(roll);
      stripNorth[h,j]=north+sin(yaw)*stripX[j]*cos(pitch)+cos(yaw)*(3-2*h)*stripOffset*cos(roll);
      stripZ[h,j]=z-(stripX[j]-floatX)*sin(pitch)+(3-2*h)*stripOffset*sin(roll)*cos(pitch);
      immersion[h,j]=(1-world.waterFraction)*previousSea[h,j]+world.waterFraction*panelSea[h,j]
        +world.swell[1]*sin(world.swell[2]+stripEast[h,j]*world.swell[3]+stripNorth[h,j]*world.swell[4])+encounter.waveSurge[h]-stripZ[h,j]
        +(if noEvent(panelSignal>1e-9) then swimmerWater[(h-1)*6+j] else swimmerWater[13]+stripX[j]*swimmerWater[14]+(3-2*h)*stripOffset*swimmerWater[15]);
      stripVolume[h,j]=(1-.30*max(0,1-encounter.integrity[(h-1)*3+div(j-1,2)+1]/45))*
        immersedVolume(.5*(referenceMass/1025)*displacementFraction[j],stripArea[j],immersion[h,j],keelDepth[j]);
      // Wetted beam of a V section contracts as its keel leaves the water.
      // The extra square root tapers the pressure towards the spray root.
      wetSpan[h,j]=noEvent(max(0,min(1,1+immersion[h,j]/keelDepth[j])));
      exitSpeed[h,j]=vertical-(stripX[j]-floatX)*cos(pitch)*pitchRate
        +(3-2*h)*stripOffset*(cos(roll)*cos(pitch)*rollRate-sin(roll)*sin(pitch)*pitchRate)
        +world.swellOmega*world.swell[1]*cos(world.swell[2]+stripEast[h,j]*world.swell[3]+stripNorth[h,j]*world.swell[4]);
      planingLift[h,j]=bottomPressure*stripArea[j]*pressureCoefficient[j]*wetSpan[h,j]*sqrt(wetSpan[h,j])
        *noEvent(max(0,1-max(0,exitSpeed[h,j])/entrySpeed));
      stripForce[h,j]=planingLift[h,j]+1025*9.80665*(stripVolume[h,j]-.5*(referenceMass/1025)*displacementFraction[j]);
    end for;
  end for;
  // Recover the local incident water at each rim from the same section
  // samples used for flotation, including swell, swimmer waves and heel.
  for h in 1:2 loop
    rimSurface[h,:]={immersion[h,1]+stripZ[h,1]-z,immersion[h,3]+stripZ[h,3]-z,immersion[h,6]+stripZ[h,6]-z};
  end for;
  sternArea=sum(stripVolume[:,1])/(cruiserStations[2]-cruiserStations[1]);
  // The aft V section has approximately half the area of its enclosing rectangle.
  sternDraft=sternArea/(halfStripBeam[1]+halfStripBeam[2]);
  when sample(0,wakeInterval) then
    // The strips radiate from their changing displacement. Their radiation
    // reaction is represented by the heave and angular damping below.
    liftSea=world.boatWater.tide+Rumoca.Marine.Environment.seaHeight(world.boatWater.tile,tip[1],tip[2]);
    priorLiftSea=if initial() then liftSea else pre(liftSea);
    panelSea=panelElevations(world.boatWater.tile,stripEast,stripNorth,world.boatWater.tide);
    previousSea=if initial() then panelSea else pre(panelSea);
  end when;
  rotation=[cos(pitch),sin(pitch)*sin(roll),sin(pitch)*cos(roll);
    0,cos(roll),-sin(roll);
    -sin(pitch),cos(pitch)*sin(roll),cos(pitch)*cos(roll)];
  spin={rollRate*cos(pitch),pitchRate,yawRate-rollRate*sin(pitch)};
  for i in 1:2 loop
    sternWave[i]=if noEvent(panelSignal>1e-9) then swimmerWater[(i-1)*6+1]
      else swimmerWater[13]+propulsion.transomX*swimmerWater[14]+(3-2*i)*propulsion.halfSpacing*swimmerWater[15];
    tabArm[i,:]=rotation*{controls.tabX,(3-2*i)*controls.tabY,controls.tabZ};
    tabDepth[i]=immersion[i,1]+stripZ[i,1]-z-tabArm[i,3];
  end for;
  driveState=cat(1,controls.shafts,propulsion.angles,controls.tabAngle,{controls.twist,sway,yawRate});
  driveForce=rotation*propulsion.force+controls.tabForce;
  driveMoment=rotation*propulsion.moment+controls.tabMoment;
  yawRotation=[cos(yaw),-sin(yaw),0;sin(yaw),cos(yaw),0;0,0,1];
  bowRollerArm=yawRotation*rotation*{5.51,0,1.38};
  bowRoller=focus+bowRollerArm;
  anchorForce=if noEvent(anchor.paid>.22 or lowerAnchor>.5) then anchor.reaction else zeros(3);
  anchorMoment=transpose(yawRotation)*cross(anchor.guide[2,:]-focus,anchorForce);
  liftRate=if sternLiftGoal>.5 and liftLevel<1 then 1/liftTravelSeconds
    elseif sternLiftGoal<=.5 and liftLevel>0 then -1/liftTravelSeconds else 0;
  sternLiftState={liftLevel,liftRate};
  liftRotation=yawRotation*rotation;
  hoistGeometry=Rumoca.Marine.Harbor.PortLift.hoist(liftLevel);
  liftOmega=yawRotation*spin;
  carrierVelocity={der(east),der(north),vertical};
  tipArm=liftRotation*hoistGeometry[1:3];tip=focus+tipArm;
  tipVelocity=carrierVelocity+cross(liftOmega,tipArm)+liftRotation*hoistGeometry[5:7]*liftRate;
  liftNormal=liftRotation[:,3];liftForward=liftRotation[:,1];
  cradleArm=liftRotation*Rumoca.Marine.Harbor.PortLift.cradle;
  cradleEye=focus+cradleArm+Rumoca.Marine.Harbor.PortLift.bridleHeight*liftNormal;
  cradleVelocity=carrierVelocity+cross(liftOmega,cradleEye-focus);
  // A four-leg bridle guides body attitude in the carrier's fore/aft direction.
  // The cable determines translational swing, and the cradle supports the stowed hull.
  // The cable solver samples every 20 ms. Between samples a seated head
  // follows the deck exactly and a suspended head coasts at its solved velocity.
  hookEye=if hoistState[14]>.5 then cradleEye else
    hoistState[1:3]+noEvent(max(0,time-lastLiftSample))*hoistState[4:6];
  hookVelocity=if hoistState[14]>.5 then cradleVelocity else hoistState[4:6];
  sternLiftPose=cat(1,hookEye-Rumoca.Marine.Harbor.PortLift.bridleHeight*liftNormal,
    hookVelocity-Rumoca.Marine.Harbor.PortLift.bridleHeight*cross(liftOmega,liftNormal),liftForward,liftNormal,liftOmega);
  sternHoistCable=cat(1,tip,hookEye,{hoistGeometry[4],hoistState[13]});
  sternHoistSeated=if sternLiftOccupied>.5 then hoistState[14] else 0;
  liftWaterline=(1-world.waterFraction)*priorLiftSea+world.waterFraction*liftSea+.5*sum(encounter.waveSurge)
    +world.swell[1]*sin(world.swell[2]+tip[1]*world.swell[3]+tip[2]*world.swell[4])
    +swimmerWater[13]+hoistGeometry[1]*swimmerWater[14]+hoistGeometry[2]*swimmerWater[15];
  liftPhase=world.swell[2]+tip[1]*world.swell[3]+tip[2]*world.swell[4];
  liftOrbitalSpeed=world.swell[1]*world.swellOmega*exp(min(0,world.swellK*(tip[3]-hoistGeometry[4]-liftWaterline)));
  liftWaterVelocity={world.boatWater.profile[1,2],world.boatWater.profile[1,3],0}+
    liftOrbitalSpeed*{cos(world.swellBearing)*sin(liftPhase),sin(world.swellBearing)*sin(liftPhase),-cos(liftPhase)};
  when sample(0,.02) then
    liftWaterWrench=RumPakStd.Worlds.Ocean.Harbor.portLiftWaterLoad(liftHydroGeometry,liftLevel,liftRate,focus,liftRotation,
      {der(east),der(north),vertical},liftOmega,liftWaterline,liftWaterVelocity,liftFormCd,liftForkExposure);
  end when;
  sternLiftWrench=cat(1,hoistState[7:9]+hoistState[10:12],
    cross(tipArm,hoistState[7:9])+cross(cradleArm,hoistState[10:12]));
  deckLoad=windage.wrench+droneLandingLoad+sternLiftWrench+liftWaterWrench+raceLoad+peerHullWrench;
  landingMoment=transpose(yawRotation)*deckLoad[4:6];
  animalMoment=transpose(yawRotation)*animalWrench[4:6];
  landingDeck=cat(1,{east,north,z,yaw,roll,-pitch,der(east),der(north),vertical},yawRotation*spin);
  anchorHolding={anchor.embedment,anchor.tension};
  anchorState=cat(1,anchor.position,anchor.orientation,bowRoller,{anchor.paid,anchor.grounded});
  when sample(0,.02) then
    // Co-simulation can revisit a sample boundary. Integrate only elapsed
    // simulation time so each interval contributes at most once.
    lastLiftSample=time;
    liftLevel=if sternLiftGoal>.5 then min(1,pre(liftLevel)+max(0,time-pre(lastLiftSample))/liftTravelSeconds)
      else max(0,pre(liftLevel)-max(0,time-pre(lastLiftSample))/liftTravelSeconds);
    hoistState=Rumoca.Marine.Harbor.hoistCableStep(pre(hoistState),max(0,time-pre(lastLiftSample)),tip,tipVelocity,
      hoistGeometry[4],hoistGeometry[8]*liftRate,cradleEye,cradleVelocity,liftRotation,liftWaterline,
      liftWaterVelocity,liftLevel,sternLiftOccupied>.5,time<1e-8);
    sternLiftBottomPose=if pre(liftLevel)>0 and liftLevel<=0 then sternLiftPose else pre(sternLiftBottomPose);
    wiperPhase=if wiperSwitch>.5 then mod(pre(wiperPhase)+.02,1.12)
      elseif pre(wiperPhase)>.001 and pre(wiperPhase)+.02<1.12 then pre(wiperPhase)+.02 else 0;
  end when;
  wiperAngle=.71*(1-cos(2*Modelica.Constants.pi*wiperPhase/1.12));
  // Cable and cradle reactions already transmit payload inertia to the hull.
  fuelMassChange=powerplant.fuelMass-.740*fuelCapacity;
  wetMass=referenceMass+encounter.waterMass+fuelMassChange;
  fuelMoment=cross(rotation*fuelCenter,{0,0,-9.80665*fuelMassChange});
  submergedDrag=max(0,min(1,(world.boatWater.tide-z-.65)/1.05));
  damageMoment=transpose(yawRotation)*encounter.collisionMoment;
  for p in 1:6 loop
    damageSurface[p]=.5*((1-world.waterFraction)*(previousSea[div(p-1,3)+1,2*mod(p-1,3)+1]+
      previousSea[div(p-1,3)+1,2*mod(p-1,3)+2])+world.waterFraction*(panelSea[div(p-1,3)+1,2*mod(p-1,3)+1]+
      panelSea[div(p-1,3)+1,2*mod(p-1,3)+2]))+
      world.swell[1]*sin(world.swell[2]+(east+cos(yaw)*encounter.bodyPoints[p,1]-sin(yaw)*encounter.bodyPoints[p,2])*world.swell[3]+
      (north+sin(yaw)*encounter.bodyPoints[p,1]+cos(yaw)*encounter.bodyPoints[p,2])*world.swell[4]);
  end for;
  encounterShark=encounter.shark;
  structuralImpact=encounter.impact;
  hullIntegrity=encounter.integrity;
  flooding=encounter.flooding;
  damagePanels=encounter.bodyPoints;
  encounterHealth=encounter.victimHealth;
  boatDamage={encounter.hullHealth,encounter.waterMass,encounter.sinkState};
  collider.position=focus;
  collider.rotation=yawRotation*rotation;
  collider.velocity=carrierVelocity;
  collider.spin=liftOmega;
  when sample(0,fleetContacts.contactPeriod) then
    peerHullWrench=RumPakStd.Worlds.Ocean.Harbor.peerHullLoad(cat(1,{1},focus,Rumoca.LieGroups.SO3.Quat.from_DCM(liftRotation),
      {der(east),der(north),vertical},liftOmega),peerSubs,false,sternLiftState);
    shoreWrench=cat(1,transpose(yawRotation)*collider.wrench[1:3],transpose(yawRotation)*collider.wrench[4:6]);
  end when;
  peerForce=fleetContacts.peerForce;
  peerContact=fleetContacts.peerContact;
  sceneForce=fleetContacts.sceneForce;
  sceneContact=fleetContacts.sceneContact;
  committeeReaction=fleetContacts.committeeReaction;

  shaftRPM=.5*sum(controls.shafts);
  thrust=propulsion.thrust;
  der(surge)=sway*yawRate+(driveForce[1]+(animalWrench[1]+peerForce[1]+sceneForce[1]+encounter.collisionForce[1]+anchorForce[1]+deckLoad[1])*cos(yaw)+(animalWrench[2]+peerForce[2]+sceneForce[2]+encounter.collisionForce[2]+anchorForce[2]+deckLoad[2])*sin(yaw)+shoreWrench[1]
    -waterContact*controls.resistance)/wetMass;
  der(yawRate)=-waterContact*yawRate/.9+(driveMoment[3]+waterContact*controls.sideX*controls.sideForce+animalWrench[6]+shoreWrench[6]+peerForce[3]+sceneForce[3]+damageMoment[3]+anchorMoment[3]+landingMoment[3])/(34000+3.6*encounter.waterMass+fuelMassChange*fuelCenter[1]^2);
  der(yaw)=yawRate;
  der(sway)=-surge*yawRate+(driveForce[2]-sin(yaw)*(animalWrench[1]+peerForce[1]+sceneForce[1]+encounter.collisionForce[1]+anchorForce[1]+deckLoad[1])+cos(yaw)*(animalWrench[2]+peerForce[2]+sceneForce[2]+encounter.collisionForce[2]+anchorForce[2]+deckLoad[2])+shoreWrench[2])/wetMass+waterContact*controls.sideForce/wetMass;
  der(east)=surge*cos(yaw)-sway*sin(yaw)+world.boatWater.profile[1,2];
  der(north)=surge*sin(yaw)+sway*cos(yaw)+world.boatWater.profile[1,3];
  der(vertical)=(sum(stripForce)+animalWrench[3]+driveForce[3]+shoreWrench[3]+encounter.collisionForce[3]+anchorForce[3]+deckLoad[3]-9.80665*(encounter.waterMass+fuelMassChange)
    -waterContact*(16500+1450*max(0,surge))*vertical)/(wetMass+waterContact*addedHeaveMass);der(z)=vertical;
  // Restoring moments about the centre of flotation. Roll stiffness accounts
  // for the raised centre of gravity; turning and thrust also trim the hull.
  der(rollRate)=(.68*stripOffset*sum(stripForce[1,j]-stripForce[2,j] for j in 1:6)
    +driveMoment[1]+animalMoment[1]+shoreWrench[4]+damageMoment[1]+anchorMoment[1]+landingMoment[1]+encounter.rollMoment+fuelMoment[1]-waterContact*((7400+18000*submergedDrag)*rollRate+1950*surge*yawRate))/(rollInertia+.65*encounter.waterMass+fuelMassChange*fuelCenter[3]^2);der(roll)=rollRate;
  der(pitchRate)=(-sum((stripX[j]-floatX)*(stripForce[1,j]+stripForce[2,j]) for j in 1:6)
    +driveMoment[2]+animalMoment[2]+shoreWrench[5]+damageMoment[2]+anchorMoment[2]+landingMoment[2]+encounter.pitchMoment+fuelMoment[2]-waterContact*(47000+5100*max(0,surge)+52000*submergedDrag)*pitchRate)/(pitchInertia+3.5*encounter.waterMass+fuelMassChange*(fuelCenter[1]^2+fuelCenter[3]^2));der(pitch)=pitchRate;
  boatPose={east,north,z,roll,pitch,yaw};
  engine={shaftRPM,sqrt(surge^2+sway^2),thrust,propulsion.steering};
end SeaRay;
