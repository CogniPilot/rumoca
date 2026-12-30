within RumPakStd.Entities.Hobie16;
model System "World-coupled Hobie16"
  parameter Rumoca.Marine.Sailing.Fidelity fidelity=Rumoca.Marine.Sailing.Fidelity.Detailed
    "Default for the rig fidelity switches";
  parameter Boolean rigidStays=fidelity==Rumoca.Marine.Sailing.Fidelity.Simplified
    "Use straight fixed stays and omit wire loads and halyard adjustment";
  parameter Boolean fixedSheets=fidelity==Rumoca.Marine.Sailing.Fidelity.Simplified
    "Use commanded sail angles and omit elastic sheet and traveler dynamics";
  parameter Boolean rigidMast=fidelity==Rumoca.Marine.Sailing.Fidelity.Simplified
    "Omit mast bending while retaining rotation at the step";
  extends RumPakStd.Systems.SailingSystem(
    final linkCount=11,final tacks=Rig.pivot,final rudderAxis=Rig.stocks,
    redeclare model Vessel=Plant,
    plant(useSectionWater=1,sectionWater=coarse,previousWater=lastCoarse,useRefinedSectionWater=true,refinedSectionWater=elevations,
      previousRefinedSectionWater=lastElevations,waterStamp=stamp,recordPanelPressure=1,
      fidelity=fidelity,rigidStays=rigidStays,fixedSheets=fixedSheets,rigidMast=rigidMast));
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
  output Real pressureJump[42]=plant.panelPressure;
  output Real panelForces[42,2,3]=Inspection.pressure(plant.rigContactVertices,pressureJump);
  output Real waterline[2,12,3]=Inspection.waterline(plant.hydroStationGeometry[:,1],plant.halfSpacing,
    plant.heave,hull.frame.rotation[3,:],plant.hydroSectionWater);
protected
  Real mount[6,3],axes[6,3,3];
  discrete Real elevations[2,12](each start=0,each fixed=true),lastElevations[2,12](each start=0,each fixed=true);
  discrete Real stamp(start=0,fixed=true);
  Real coarse[2,6],lastCoarse[2,6];
  Real sailCentre[2,3],forceSite[2,3];
  final parameter Real ribbonPeriod(unit="s")=.02;
  discrete Real ribbons[8,2,3,3](each start=0,each fixed=true);
equation
  when sample(0,ribbonPeriod) then
    ribbons=Rig.moveTapes(pre(ribbons),pre(plant.tapeSite),
      pre(plant.rigGravity),pre(plant.sailTail),time,ribbonPeriod);
  end when;
  (mainCloth,jibPanels,spine)=Rigging.loft(plant.rigContactVertices,plant.mastStations,
    plant.standingPaths[3,:,:],plant.mainGooseneck,axes[1,:,:],plant.mainClewOffset,plant.mastRotation);
  wires=Rigging.standing(plant.standingPaths);
  (hardware,running)=Rigging.attachments(spine,wires,mainCloth,jibPanels,axes[1,:,:]);
  (tapePads,portTufts,starboardTufts)=Rig.tapePaths(ribbons,cat(1,mainCloth,jibPanels),plant.sheetRotation);
  streamers=Rigging.bridleTapes(plant.rigContactCapsules[21:22,:],plant.shroudTail,hull.frame.rotation[3,:]);
  (mount,axes)=Rig.tackle(plant.sheetPath,plant.mainBlockPins,plant.rigContactVertices[41:64,:],
    plant.mainGooseneck,plant.sheetRotation[1,:,:],plant.boomElevation);
  for k in 1:6 loop
    rendered.linkPose[k+5,:]=cat(1,sites[1,:]+hull.frame.rotation*mount[k,:],
      Rumoca.LieGroups.SO3.Quat.from_DCM(hull.frame.rotation*axes[k,:,:]*Rig.toGltf));
  end for;
  sheets=Rig.sheetFalls(plant.sheetPath,mount,axes,plant.jibSheetPins,plant.blockStack);
  fittings[1,:]=plant.mainBlockPins[1,:]+{0,0,-.040};
  for side in 1:2 loop
    fittings[1+side,:]=.5*(plant.jibSheetPins[2*side,:]+plant.jibSheetPins[2*side+1,:])
      +{0,(2*side-3)*.53,-.04};
  end for;
  for row in 1:8 loop
    fittings[3+row,:]=plant.rigContactVertices[4*row+4,:];
  end for;
  for row in 1:4 loop
    fittings[11+row,:]=plant.rigContactVertices[44+4*row,:];
  end for;
  sections=Rig.sections(plant.stationGeometry,plant.beamFraction,plant.halfSpacing);
  for h in 1:2 loop
    for k in 1:6 loop
      coarse[h,k]=.5*(elevations[h,2*k-1]+elevations[h,2*k]);
      lastCoarse[h,k]=.5*(lastElevations[h,2*k-1]+lastElevations[h,2*k]);
    end for;
  end for;
  when sample(0,.1) then
    elevations={world.surfaceSamples({sites[1,:]+hull.frame.rotation*
      {plant.hydroStationGeometry[i,1],(3-2*h)*plant.halfSpacing,0} for i in 1:12},time,world.data) for h in 1:2};
    lastElevations=if initial() then elevations else pre(elevations);
    stamp=time;
  end when;
  moments=Inspection.sheetMoments(tacks,plant.axisX,plant.axisZ,torques);
  for i in 1:2 loop
    sailCentre[i,:]=plant.rigContactVertices[if i==1 then 14 else 50,:];
    forceSite[i,:]=tacks[i,:]+plant.sheetRotation[i,:,:]*Inspection.lineOfAction(
      plant.sailFluidForce[i,:],plant.sailFluidMoment[i,:],
      transpose(plant.sheetRotation[i,:,:])*(sailCentre[i,:]-tacks[i,:]));
    (loads[i,:,:],strength[i])=Rumoca.GUI.inspectionArrow(forceSite[i,:],
      plant.sheetRotation[i,:,:]*plant.sailFluidForce[i,:],65);
    (airFlow[i,:,:],windSpeed[i])=Rumoca.GUI.inspectionArrow(sailCentre[i,:],
      plant.sheetRotation[i,:,:]*plant.rigAir[i,:],1.5);
    (currentFlow[i,:,:],waterSpeed[i])=Rumoca.GUI.inspectionArrow(zeros(3),
      transpose(hull.frame.rotation)*(if i==1 then drift else water[1,:]),.35);
  end for;
  for j in 1:3 loop
    (loads[2+j,:,:],strength[2+j])=Rumoca.GUI.inspectionArrow(
      if j==1 then plant.mainBlockPins[2,:] else plant.jibSheetPins[1,:],plant.sheetForce[j,:],65);
  end for;
  for k in 1:4 loop
    (loads[5+k,:,:],strength[5+k])=Rumoca.GUI.inspectionArrow(
      transpose(plant.rotation)*plant.foilArm[k,:],plant.bodyLoad[k,:],65);
  end for;
  rendered.linkPose[5,:]=cat(1,sites[1,:]+hull.frame.rotation*{
    Rig.stocks[1,1]+Rig.tillerArm*cos(plant.rudder),-Rig.tillerArm*sin(plant.rudder),Rig.tillerHeight},
    rendered.pose.q);
end System;
