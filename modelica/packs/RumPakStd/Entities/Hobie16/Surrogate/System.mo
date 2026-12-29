within RumPakStd.Entities.Hobie16.Surrogate;
model System "Hobie rig and contacts driven by a sampled boat"
  import Sailing=Rumoca.Marine.Sailing;
  import Sections=Rumoca.Marine.Sailing.Sailboat;
  extends RumPakStd.Systems.SailingPlatform(redeclare model Vessel=Boat,
    final linkCount=11,final tacks=Rig.pivot,final rudderAxis=Rig.stocks,
    hull(final contactStep=dt,final sites=contactSites,final meshes=dockHulls,final faces=Sailing.Shore.pontoonFaces(),
      frame(velocity={plant.ve,plant.vn,plant.vertical},spin=hull.frame.rotation*spin)),
    plant(launch={spawn.positionENU[1],spawn.positionENU[2],spawn.yawENU},
      seaState=world.seaState,contact=hull.frame.wrench+externalWrench,field=cat(1,air[1,1:2],drift[1:2],wave,
      {surface[1],sum(elevations)/24,(sum(elevations[:,9:12])-sum(elevations[:,1:4]))/8,
      (sum(elevations[1,:])-sum(elevations[2,:]))/12})));
  final parameter Real contactSites[78,4]=Sailing.HullContact.hullSites(keelStations,hullWidths,hullOffset,true);
  final parameter Real pontoon[96,3]=Sailing.Shore.pontoonVertices();
  final parameter Real dockHulls[2,96,3]={{{pontoon[j,k]+(if k==2 then (3-2*i)*hullOffset else 0)
    for k in 1:3} for j in 1:96} for i in 1:2};
  final parameter Real stations[6,6]=Sections.hullStations(keelStations,hullWidths,.23,2.65);
  final parameter Real refined[12,6]=Sections.hullStations(Sections.splitStations(keelStations,2),
    Sections.splitStations(hullWidths,2),.23,2.65);
  output Real fleetPose[7]={plant.east,plant.north,heading,plant.ve,plant.vn,plant.yawRate,plant.heave};
  output Real fleetTilt[2]={heel,plant.pitch};
  output Real bowSources[14,6]=plant.bowSources;
  output Real sheets[10,9,3] "Mainsheet and jib falls from the loaded sheet solution";
  output Real tapePads[8,2,3],portTufts[24,3],starboardTufts[24,3];
  extends Rigging.Display;
  output Real crewCentre[1,3]=[plant.ballastX,plant.ballastY,plant.ballastZ]
    "Crew mass centre in the same frame as the deck hardware";
  output Real fittings[15,3] "Three travelers and twelve batten tips";
  output Real blades[36,3]=Rig.rudderSections(plant.rudder);
  output Real sections[12,8,3] "Sections used by hull hydrostatics";
  output Real loads[9,2,3] "Sail loads, tackle forces and wet foil forces in hull axes";
  output Real strength[9] "Resultant force magnitudes [N]";
  output Real moments[2,13,3],torques[2]={plant.sheetYaw[1],sum(plant.sheetYaw[2:3])};
  output Real airFlow[2,2,3],windSpeed[2] "Apparent airflow in the moving sail frame";
  output Real currentFlow[2,2,3],waterSpeed[2] "Drift and total water velocity sampled at the hull datum";
  output Real pressureJump[42]=plant.geometry[256:297];
  output Real panelForces[42,2,3]=Inspection.pressure(plant.rigContactVertices,pressureJump);
  output Real waterline[2,12,3]=Inspection.waterline(refined[:,1],hullOffset,
    plant.heave,hull.frame.rotation[3,:],elevations);
protected
  Real mount[6,3],axes[6,3,3];
  discrete Real elevations[2,12](each start=0,each fixed=true);
  discrete Real ribbons[8,2,3,3](each start=0,each fixed=true);
  Real mainPins[2,3],jibPins[5,3],path[3,9,3];
  Real spin[3]={plant.rollRate,plant.pitchRate,plant.yawRate};
  Real apparentFlow[3]=transpose(hull.frame.rotation)*(air[1,:]-hull.frame.velocity);
  final parameter Real foils[4,3]=[.15,1.02,-.12;-2.42,1.02,-.21;.15,-1.02,-.12;-2.42,-1.02,-.21];
  Real sailCentre[2,3],forceSite[2,3];
equation
  when sample(0,dt) then
    elevations={world.surfaceSamples({sites[1,:]+hull.frame.rotation*
        {refined[i,1],(3-2*h)*hullOffset,0} for i in 1:12},time,world.data) for h in 1:2};
    ribbons=tufts(pre(ribbons),plant.geometry[1:192],plant.sheetRotation,
      -9.81*hull.frame.rotation[3,:],apparentFlow,spin,time);
    (mainPins,jibPins,path)=tacklePaths(hull.frame.rotation,plant.mainCar,plant.jibCar,
      plant.mainGooseneck,plant.sheetRotation[1,:,:],plant.boomElevation,plant.rigContactVertices[44,:],
      plant.linePaid,surface[1]-plant.heave,plant.jibWorkingSide);
  end when;
  (mainCloth,jibPanels,spine)=Rigging.loft(plant.rigContactVertices,plant.mastStations,
    plant.standingPaths[3,:,:],plant.mainGooseneck,axes[1,:,:],plant.mainClewOffset,plant.mastRotation);
  wires=Rigging.standing(plant.standingPaths);
  (hardware,running)=Rigging.attachments(spine,wires,mainCloth,jibPanels,axes[1,:,:]);
  (tapePads,portTufts,starboardTufts)=Rig.tapePaths(ribbons,cat(1,mainCloth,jibPanels),plant.sheetRotation);
  streamers=Rigging.bridleTapes(plant.rigContactCapsules[21:22,:],
    {Sections.streamerDirection(apparentFlow-cross(spin,.5*(plant.rigContactCapsules[20+i,1:3]+
      plant.rigContactCapsules[20+i,4:6])),-hull.frame.rotation[3,:],1.225) for i in 1:2},
    hull.frame.rotation[3,:]);
  (mount,axes)=Rig.tackle(path,mainPins,plant.rigContactVertices[41:64,:],
    plant.mainGooseneck,plant.sheetRotation[1,:,:],plant.boomElevation);
  for k in 1:6 loop
    rendered.linkPose[k+5,:]=cat(1,sites[1,:]+hull.frame.rotation*mount[k,:],
      Rumoca.LieGroups.SO3.Quat.from_DCM(hull.frame.rotation*axes[k,:,:]*Rig.toGltf));
  end for;
  sheets=Rig.sheetFalls(path,mount,axes,jibPins,.295);
  fittings[1,:]=mainPins[1,:]+{0,0,-.040};
  for side in 1:2 loop
    fittings[1+side,:]=.5*(jibPins[2*side,:]+jibPins[2*side+1,:])
      +{0,(2*side-3)*.53,-.04};
  end for;
  for row in 1:8 loop
    fittings[3+row,:]=plant.rigContactVertices[4*row+4,:];
  end for;
  for row in 1:4 loop
    fittings[11+row,:]=plant.rigContactVertices[44+4*row,:];
  end for;
  sections=Rig.sections(stations,{0,.46,.86,1},hullOffset);
  moments=Inspection.sheetMoments(tacks,-sin(rakes),cos(rakes),torques);
  for i in 1:2 loop
    sailCentre[i,:]=plant.rigContactVertices[if i==1 then 14 else 50,:];
    forceSite[i,:]=tacks[i,:]+plant.sheetRotation[i,:,:]*Inspection.lineOfAction(
      plant.geometry[307+3*i:309+3*i],plant.geometry[313+3*i:315+3*i],
      transpose(plant.sheetRotation[i,:,:])*(sailCentre[i,:]-tacks[i,:]));
    (loads[i,:,:],strength[i])=Rumoca.GUI.inspectionArrow(forceSite[i,:],
      plant.sheetRotation[i,:,:]*plant.geometry[307+3*i:309+3*i],65);
    (airFlow[i,:,:],windSpeed[i])=Rumoca.GUI.inspectionArrow(sailCentre[i,:],
      apparentFlow,1.5);
    (currentFlow[i,:,:],waterSpeed[i])=Rumoca.GUI.inspectionArrow(zeros(3),
      transpose(hull.frame.rotation)*(if i==1 then drift else water[1,:]),.35);
  end for;
  for j in 1:3 loop
    (loads[2+j,:,:],strength[2+j])=Rumoca.GUI.inspectionArrow(
      if j==1 then mainPins[2,:] else jibPins[1,:],plant.geometry[319+3*j:321+3*j],65);
  end for;
  for k in 1:4 loop
    (loads[5+k,:,:],strength[5+k])=Rumoca.GUI.inspectionArrow(
      foils[k,:],plant.geometry[295+3*k:297+3*k],65);
  end for;
  rendered.linkPose[5,:]=cat(1,sites[1,:]+hull.frame.rotation*{
    Rig.stocks[1,1]+Rig.tillerArm*cos(plant.rudder),-Rig.tillerArm*sin(plant.rudder),Rig.tillerHeight},
    rendered.pose.q);
end System;
