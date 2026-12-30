within RumPakStd.Entities.Actor;
model Walker "Ground-following human driven by planar velocity"
  output Real jointAngles[14,2]=Momentum.jointAngles(
    Rumoca.Rendering.StreetView.gaitPhase(distance,stature),walking,0,0);
  extends Rumoca.Simulation.Robotics.Body(rendered(final maxLinks=linkCount));
  extends Character;
  output AnimationState animation=AnimationState(distance=distance,speed=stepLength/tick,seated=false,hike=0);
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=1,
    body={xy[1],xy[2],supportHeight+stature/2,radius,radius,stature/2,0,bodyId});
  parameter Real startXY[2]=spawn.positionENU[1:2],initialHeading=spawn.yawENU;
  parameter Real radius(min=.05)=.21;
  parameter Real tick(unit="s",min=.001)=.02;
  input Boolean controlledFacing=false;
  input Real facing(unit="rad")=initialHeading;
  input Real velocityENU[2](each unit="m/s")=zeros(2);
  input Real supportHeight(unit="m")=groundQuery.height[1]
    "Override with a floor or boardwalk height for an interior or elevated walkway";
  input Real spawnOffset[2](each unit="m")=zeros(2) "Placement offset held constant after spawning";
  output Real xy[2]=localXY+spawnOffset;
protected
  Real walking(start=0,fixed=true);
  Rumoca.Simulation.Systems.Collision.TerrainQuery groundQuery(
    final nSites=1,sites=[xy[1],xy[2],0]);
  discrete Real localXY[2](start=startXY,each fixed=true),heading(start=initialHeading,fixed=true);
  discrete Real distance(unit="m",start=0,fixed=true),stepLength(start=0,fixed=true);
  Real solids[nObstacles+nBodies+1,7];
equation
  der(walking)=(Rumoca.Rendering.StreetView.gaitWeight(stepLength/tick)-walking)/.16;
  for i in 1:nObstacles loop
    solids[i,:]=obstacles[i,:];
  end for;
  for i in 1:nBodies loop
    solids[nObstacles+i,:]=bodies[i,1:7];
  end for;
  solids[nObstacles+nBodies+1,:]=zeros(7);
  when sample(tick,tick) then
    localXY=walkStep(pre(localXY)+spawnOffset,pre(supportHeight),tick*velocityENU,solids,radius,stature)-spawnOffset;
    stepLength=sqrt((localXY-pre(localXY))*(localXY-pre(localXY)));
    distance=pre(distance)+stepLength;
    heading=if controlledFacing then facing elseif stepLength>1e-6 then atan2(localXY[2]-pre(localXY[2]),localXY[1]-pre(localXY[1])) else pre(heading);
  end when;
  sites[1,:]={xy[1],xy[2],supportHeight};
  rendered.pose.r=sites[1,:];
  rendered.pose.q={cos(heading/2),0,0,sin(heading/2)};
  rendered.nLinks=linkCount;
  rendered.linkPose=bodyPose(rendered.pose.r,rendered.pose.q,
    Rumoca.Rendering.StreetView.swing(distance,stepLength/tick),scale=stature/1.72);
end Walker;
