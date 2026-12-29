within RumPakStd.Systems;
partial model SailingSystem "Detailed sailing plant with wave, race and obstacle loads"
  extends SailingPlatform(
    redeclare replaceable model Vessel=Rumoca.Marine.Sailing.Sailboat constrainedby Rumoca.Marine.Sailing.Sailboat,
    hull(final sites=plant.contactSites,final meshes=plant.dockHulls,final faces=plant.pontoonContactFaces,
      frame(velocity=plant.landingDeck[7:9],spin=plant.landingDeck[10:12])),
    plant(obstacleWrench=hull.frame.wrench+externalWrench,
      launchEast=spawn.positionENU[1],launchNorth=spawn.positionENU[2],
      launchHeading=spawn.yawENU,launchHeight=spawn.positionENU[3]+.2,
      windEast=air[1,1],windNorth=air[1,2],currentEast=drift[1],currentNorth=drift[2],
      waveHeight=surface[1],waveRoll=0,wavePitch=0,orbitalEast=wave[1],orbitalNorth=wave[2],orbitalUp=wave[3],
      useSectionWater=0,sectionWater=zeros(2,6),previousWater=zeros(2,6),waterStamp=0,
      swellAmplitude=0,reachTrial=0,jibTrimInput=0,traffic=zeros(4,9),droneLoad=zeros(6),
      refinedSectionWater=zeros(2,plant.hydroPanelCount),previousRefinedSectionWater=zeros(2,plant.hydroPanelCount),
      raceGoal=raceGoal,navigationMarks=navigationMarks,tacticalCourse=tacticalCourse,
      sceneTilt=sceneTilt,sceneTraffic=sceneTraffic,wakeEast=0,wakeNorth=0,wakeYaw=0));
  input Real raceGoal[3]=zeros(3),navigationMarks[8,9]=zeros(8,9),tacticalCourse[3]=zeros(3);
  input Real sceneTilt[6,2]=zeros(6,2),sceneTraffic[6,9]=zeros(6,9);
  final parameter Real hullStations[7]=plant.stationX,hullWidths[7]=plant.beamHalf,hullOffset=plant.halfSpacing;
  output Real hullHits[2]=plant.sceneContact[1:2];
  output Real vangTension=plant.vangTension;
  annotation(Documentation(info="<html>
<p>Use this specialization of
<a href=\"modelica://RumPakStd.Systems.SailingPlatform\">SailingPlatform</a>
for a detailed <a href=\"modelica://Rumoca.Marine.Sailing.Sailboat\">Sailboat</a>.
Redeclare <code>Vessel</code> with the boat's plant and set the rig pivots
and link count. The <a href=\"modelica://RumPakStd.Entities.PilothouseSloop.System\">Pilothouse Sloop</a>
shows the minimum setup.</p>
<p>The plant starts 0.2 m above the spawn elevation at the specified
horizontal position and heading. Its contact sites, hull meshes and
pontoon faces define the collision geometry. Use <code>externalWrench</code>
to add force and moment in east, north and up coordinates to the contact load.</p>
<p>By default the plant receives surface height and orbital velocity at
one site. For waves that vary along the hull, see how the
<a href=\"modelica://RumPakStd.Entities.Hobie16.System\">Hobie 16</a>
supplies current and previous section heights with their sample time.
Leave the race and traffic inputs at zero when sailing alone.</p>
</html>"));
end SailingSystem;
