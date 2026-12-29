// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.AgibotA3Ultra;
model Walker "Swept kinematic walking on terrain. P1System supplies the separate rigid-body training plant."
  extends Rumoca.Simulation.Robotics.SampledBody(final nSites=1,final linkCount=16,
    body={xy[1],xy[2],ground.height[1]+height/2,radius,radius,height/2,heading,bodyId});
  parameter Real tick(unit="s",min=.001)=.02;
  parameter Real radius(unit="m",min=.05)=.30;
  parameter Real height(unit="m")=1.70;
  parameter Real stepSize(unit="m",min=.1)=.48;
  input Real velocity(unit="m/s")=0;
  input Real yawRate(unit="rad/s")=0;
  output Real speed(unit="m/s")=travel/tick;
  discrete output Real distance(unit="m",start=0,fixed=true);
  discrete output Real blocked(start=0,fixed=true);
  output Real steps=noEvent(floor(distance/stepSize));
protected
  discrete Real xy[2](start=spawn.positionENU[1:2],each fixed=true);
  discrete Real heading(start=spawn.yawENU,fixed=true);
  discrete Real travel(unit="m",start=0,fixed=true);
  Rumoca.Simulation.Systems.Collision.TerrainQuery ground(final nSites=1,sites=[xy[1],xy[2],0]);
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
    heading=pre(heading)+tick*yawRate;
    xy=RumPakStd.Entities.Actor.walkStep(pre(xy),pre(ground.height[1]),
      tick*velocity*{cos(heading),sin(heading)},solids,radius,height);
    travel=sqrt((xy-pre(xy))*(xy-pre(xy)));
    blocked=if travel+0.0001<abs(velocity)*tick then 1 else 0;
    distance=pre(distance)+travel;
  end when;
  sites[1,:]={xy[1],xy[2],ground.height[1]};
  rendered.pose.q={cos(heading/2),0,0,sin(heading/2)};
  rendered.linkPose=walkingFrames(sites[1,:],rendered.pose.q,Modelica.Constants.pi*distance/stepSize,
    noEvent(sign(velocity)*min(1,speed/.55)));
end Walker;
