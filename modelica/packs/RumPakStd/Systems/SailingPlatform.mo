within RumPakStd.Systems;
partial model SailingPlatform "Common world coupling, controls and rig observations at every fidelity"
  extends Rumoca.Simulation.Robotics.WindWaterSystem(final nSites=1,body=hull.body,
    spawn(positionENU={-8,-7,0},heading=Modelica.Constants.pi/2+2.1));
  parameter Real tacks[2,3] "Mainsail and jib hinge points in the authored rig, FLU metres";
  parameter Real rudderAxis[:,3] "Rudder stocks, port first on twin hulls";
  replaceable model Vessel = Rumoca.Marine.Sailing.Sailboat constrainedby Rumoca.Marine.Sailing.SailingVessel;
  input Real manualHelm=0,rudderInput=0,trimInput=0,vangInput=.5;
  input Real downhaulInput=0,outhaulInput=.65,sailVortexLattice=0,deckManual=0;
  input Real mainCarInput=0,jibCarInput=0,jibSheetCommand=3,manualJibAssist=1;
  input Real jibHalyardInput=.55,ballastManual=0,ballastCmdX=0,ballastCmdY=0;
  input Real externalWrench[6]=zeros(6) "Additional force and moment at the hull, ENU";
  final parameter Real ballastTrapezeReach=plant.ballastTrapezeReach;
  output Real contact=sqrt(sum(hull.frame.wrench[1:3].^2));
  output Real activeSailAerodynamics=plant.activeSailAerodynamics;
  output Real heading=plant.heading;
  output Real surge=plant.surge;
  output Real sway=plant.sway;
  output Real heel=plant.heel;
  output Real signedLogSpeed=plant.signedLogSpeed;
  output Real cupSpeed=plant.cupSpeed;
  output Real vane=plant.vane;
  output Real rudder=plant.rudder;
  output Real payout=plant.payout;
  output Real ballastX=plant.ballastX;
  output Real ballastY=plant.ballastY;
  output Real travelerEase=plant.travelerEase;
  output Real jibCar=plant.jibCar;
  output Real jibSheet=plant.jibSheet;
  output Real jibWorkingSide=plant.jibWorkingSide;
  output Real jibSheetLoads[2]=plant.jibSheetLoads;
  output Real mainTension=plant.mainTension;
  output Real trim[2]=plant.trim;
  output Real sheetYaw[3]=plant.sheetYaw;
  output Real downhaulTension=plant.downhaulTension;
  output Real mainClewOffset=plant.mainClewOffset;
  output Real jibHalyardTension=plant.jibHalyardTension;
  output Real standingPaths[4,3,3]=plant.standingPaths;
  output Real rigContactCapsules[28,7]=plant.rigContactCapsules;
  output Real rigContactVertices[64,3]=plant.rigContactVertices;
  output Real racerState[11]={1,plant.heading,plant.heel,plant.pitch,plant.heave,
    plant.ve,plant.vn,plant.yawRate,plant.vertical,plant.rollRate,plant.pitchRate};
  output Real bowRig[4,7]=cat(1,plant.rigContactCapsules[21:22,:],plant.rigContactCapsules[12:13,:]);
protected
  Real wave[3]=world.orbital(sites[1,:],time,world.data);
  Real drift[3]=water[1,:]-wave "Background drift of the through-water reference frame";
  Rumoca.Simulation.Systems.ShellContacts hull(bodyId=bodyId,
    final nObstacles=nObstacles+nBodies,boxes=cat(1,obstacles,bodies[:,1:7]),
    frame(position=sites[1,:],rotation=Rumoca.Marine.Sailing.RigContact.bodyRotation(heading,heel,plant.pitch)));
  Vessel plant(
    manualHelm=manualHelm,rudderInput=rudderInput,trimInput=trimInput,
    vangInput=vangInput,downhaulInput=downhaulInput,outhaulInput=outhaulInput,
    sailVortexLattice=sailVortexLattice,deckManual=deckManual,mainCarInput=mainCarInput,
    jibCarInput=jibCarInput,jibSheetCommand=jibSheetCommand,manualJibAssist=manualJibAssist,
    jibHalyardInput=jibHalyardInput,ballastManual=ballastManual,ballastCmdX=ballastCmdX,
    ballastCmdY=ballastCmdY);
equation
  sites[1,:]={plant.east,plant.north,plant.heave};
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.from_DCM(hull.frame.rotation);
  for i in 1:2 loop
    rendered.linkPose[i,:]=cat(1,sites[1,:]+hull.frame.rotation*tacks[i,:],
      Rumoca.LieGroups.SO3.Quat.from_DCM(hull.frame.rotation*plant.sheetRotation[i,:,:]));
  end for;
  for i in 1:size(rudderAxis,1) loop
    rendered.linkPose[i+2,:]=cat(1,sites[1,:]+hull.frame.rotation*rudderAxis[i,:],
      Rumoca.LieGroups.SO3.Quat.product(rendered.pose.q,{cos(plant.rudder/2),0,0,-sin(plant.rudder/2)}));
  end for;
  annotation(Documentation(info="<html>
<p>Extend this base to couple a sailing vessel to a world. Redeclare
<code>Vessel</code> with a model that implements
<a href=\"modelica://Rumoca.Marine.Sailing.SailingVessel\">SailingVessel</a>.
The specialization supplies hull contact geometry and motion and connects
the environmental and contact loads to the plant. See the
<a href=\"modelica://RumPakStd.Entities.Hobie16.Surrogate.System\">reduced Hobie 16</a>
or use <a href=\"modelica://RumPakStd.Systems.SailingSystem\">SailingSystem</a>
for a detailed boat.</p>
<p>Specify <code>tacks</code> and <code>rudderAxis</code> in metres along
the hull's forward, left and up axes. Reserve the first two rendered links
for the mainsail and jib, followed by one per rudder, port first. Include
any additional moving parts in <code>linkCount</code>.</p>
<p>The world sample follows the hull datum. The background drift subtracts
wave orbital velocity from total water velocity so a vessel can apply wave
motion separately. <code>contact</code> reports the magnitude of the
resultant hull contact force in newtons.</p>
</html>"));
end SailingPlatform;
