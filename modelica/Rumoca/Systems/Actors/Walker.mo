within Rumoca.Systems.Actors;
model Walker "Ground-following human driven by planar velocity"
  extends Rumoca.Simulation.Robotics.Body(rendered(final maxLinks=linkCount));
  input Appearance appearance;
  output Integer look[4]=wardrobe(appearance);
  output AnimationState animation=AnimationState(distance=distance,speed=stepLength/tick,seated=false,hike=0);
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=1,
    body={xy[1],xy[2],supportHeight+height/2,radius,radius,height/2,0,bodyId});
  parameter Real startXY[2]={0,0},initialHeading=0;
  parameter Real radius(min=.05)=.21,height(min=.5)=1.72;
  parameter Real tick(unit="s",min=.001)=.02;
  input Real velocityENU[2](each unit="m/s")=zeros(2);
  input Real supportHeight(unit="m")=world.terrain({xy[1],xy[2],0},time,worldData)
    "Override with a floor or boardwalk height for an interior or elevated walkway";
  input Real spawnOffset[2](each unit="m")=zeros(2) "Placement offset held constant after spawning";
  Real xy[2]=localXY+spawnOffset;
  discrete Real localXY[2](start=startXY,each fixed=true),heading(start=initialHeading,fixed=true);
  discrete Real distance(unit="m",start=0,fixed=true),stepLength(start=0,fixed=true);
protected
  Real solids[nObstacles+nBodies+1,7];
equation
  for i in 1:nObstacles loop
    solids[i,:]=obstacles[i,:];
  end for;
  for i in 1:nBodies loop
    solids[nObstacles+i,:]=bodies[i,1:7];
  end for;
  solids[nObstacles+nBodies+1,:]=zeros(7);
  when sample(tick,tick) then
    localXY=walkStep(pre(localXY)+spawnOffset,pre(supportHeight),tick*velocityENU,solids,radius,height)-spawnOffset;
    stepLength=sqrt((localXY-pre(localXY))*(localXY-pre(localXY)));
    distance=pre(distance)+stepLength;
    heading=if stepLength>1e-6 then atan2(localXY[2]-pre(localXY[2]),localXY[1]-pre(localXY[1])) else pre(heading);
  end when;
  sites[1,:]={xy[1],xy[2],supportHeight};
  rendered.pose.r=sites[1,:];
  rendered.pose.q={cos(heading/2),0,0,sin(heading/2)};
  rendered.nLinks=linkCount;
  rendered.linkPose=bodyPose(rendered.pose.r,rendered.pose.q,
    .52*min(1,stepLength/tick)*sin(2*Modelica.Constants.pi*distance/1.45));
end Walker;
