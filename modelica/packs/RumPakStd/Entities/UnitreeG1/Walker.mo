// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.UnitreeG1;
model Walker "Kinematic biped with terrain-following soles and a swept collision footprint"
  extends Rumoca.Simulation.Robotics.SampledBody(final nSites=7,final linkCount=30,
    body={xy[1],xy[2],floorHeight+height/2,radius,radius,height/2,heading,bodyId});
  input Real velocity(unit="m/s")=0;
  input Real yawRate(unit="rad/s")=0;
  input Real bend(min=0,max=1)=0;
  parameter Real tick(unit="s",min=0.001)=0.02;
  parameter Real radius(unit="m",min=0.05)=0.235;
  output Real speed(unit="m/s")=travel/tick;
  discrete output Real distance(unit="m",start=0,fixed=true);
  output Real steps=noEvent(floor(2*cycles));
  output Real pelvisHeight(unit="m")=coordinates[3]-floorHeight;
  discrete output Real blocked(start=0,fixed=true);
  output Real coordinates[36] "Pelvis position, scalar-first quaternion and the 29 hinge targets";
protected
  discrete Real xy[2](start=spawn.positionENU[1:2],each fixed=true);
  discrete Real heading(start=spawn.yawENU,fixed=true);
  discrete Real travel(start=0,fixed=true),cycles(start=0,fixed=true);
  Real solids[nObstacles+nBodies+1,7];
  Real height(unit="m")=1.33-0.11*bend;
  Real moving=noEvent(min(1,(speed+0.22*abs(yawRate))/0.35));
  Real cadence(unit="Hz")=0.82+0.62*speed+0.13*abs(yawRate);
  Real foot[2,2] "Desired fore-aft displacement and swing clearance";
  Real samples[nSites,3];
  Rumoca.Simulation.Systems.Collision.TerrainQuery ground(final nSites=nSites,sites=samples);
  Real floorHeight(unit="m")=ground.height[1];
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
    xy=RumPakStd.Entities.Actor.walkStep(pre(xy),pre(floorHeight),
      tick*velocity*{cos(heading),sin(heading)},solids,radius,height);
    travel=sqrt((xy-pre(xy))*(xy-pre(xy)));
    blocked=if travel+0.0001<abs(velocity)*tick then 1 else 0;
    distance=pre(distance)+travel;
    cycles=pre(cycles)+(if moving>0.01 then cadence*tick else 0);
  end when;
  foot=Gait.stride(cycles,cadence,noEvent(sign(velocity))*speed,yawRate,moving);
  samples=Gait.sites(xy,heading,foot);
  for i in 1:nSites loop
    sites[i,:]={samples[i,1],samples[i,2],ground.height[i]};
  end for;
  coordinates=Gait.targets(xy,heading,foot,ground.height,bend,moving);
  rendered.pose.q=coordinates[4:7];
  rendered.linkPose=Gait.frames(coordinates);
end Walker;
