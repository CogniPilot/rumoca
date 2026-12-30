// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Hobie16;
model FleetBoat "Sampled race boat sharing the player's motion model without its close-up sail mesh"
  import Sailing=Rumoca.Marine.Sailing;
  extends Rumoca.Simulation.Robotics.Body;
  outer Rumoca.Simulation.Robotics.EarthWorld world;
  parameter Real startPose[3] "Initial east, north and heading";
  input Real present(min=0,max=1);
  input Real load[3] "East and north contact force, and yaw moment";
  Rumoca.Simulation.Core.CommandedSlot commands(n=2) "Course in radians and sail power fraction";
  Rumoca.Simulation.Robotics.ShellPort shell;
  output Real wind[2]=air[1:2];
  output Real logSpeed=sqrt(surge^2+sway^2);
  output Real racerState[11]={present,heading,heel,pitch,heave,ve,vn,yawRate,vertical,rollRate,pitchRate};
  output Real track[9]={present*(id+1),east,north,heading,ve,vn,yawRate,heave,1};
protected
  extends Surrogate.Motion(final launch=startPose,enabled=present,seaState=world.seaState,
    contact=shell.wrench+{load[1],load[2],0,0,0,load[3]},
    field=cat(1,wind,drift[1:2],wave,{waterline[1],sum(waterline[2:5])/4,
      waterline[2]-waterline[3],waterline[4]-waterline[5]}));
  constant Real probes[5,3]=[0,0,0;1.6,0,0;-1.6,0,0;0,hullOffset,0;0,-hullOffset,0];
  discrete Real air[3](each start=0,each fixed=true),wave[3](each start=0,each fixed=true);
  discrete Real drift[3](each start=0,each fixed=true),waterline[5](each start=0,each fixed=true);

  function trimForCourse "Map the skipper's orders to the helm and mainsheet controls"
    input Real order[2],yaw,surge,sway,rate,payout,sea[11],seaState;
    output Real u[18];
  protected
    Real helm,windAngle,apparent[2],reach,target,ease;
  algorithm
    helm:=(if surge<-.12 then -1 else 1)*(1.35*Sailing.SailingTactics.wrap(order[1]-yaw)-.45*rate)/.54;
    apparent:=sea[3:4]-sea[1:2];
    windAngle:=abs(atan2(sway-sin(yaw)*apparent[1]+cos(yaw)*apparent[2],
      surge+cos(yaw)*apparent[1]+sin(yaw)*apparent[2]));
    reach:=min(1,max(0,(windAngle-.8)/.76));
    target:=(1-reach)*.06+reach*.88*sin(min(1.4,max(0,windAngle-.32))/2)+.51*(1-order[2]);
    ease:=(min(.59,target)-payout)/(.24*.3);
    u:={max(-1,min(1,helm)),max(-1,min(1,ease)),0,.5,.5,.65,0,0,0,1,0,.2,.45,2,.55,0,0,seaState};
  end trimForCourse;
equation
  when sample(0,Surrogate.dt) then
    controls=trimForCourse(pre(commands.u),pre(heading),pre(surge),pre(sway),pre(yawRate),pre(state[30]),pre(sea),seaState);
    air=if present>.5 then world.air(shell.position,time,world.data) else zeros(3);
    wave=if present>.5 then world.orbital(shell.position,time,world.data) else zeros(3);
    drift=if present>.5 then world.water(shell.position,time,world.data)-wave else zeros(3);
    waterline=if present>.5 then world.surfaceSamples(
      {shell.position+shell.rotation*probes[i,:] for i in 1:5},time,world.data) else zeros(5);
  end when;
  shell.position={east,north,heave};
  shell.rotation=Sailing.RigContact.bodyRotation(heading,heel,pitch);
  shell.velocity={ve,vn,vertical};
  shell.spin=Sailing.RigContact.angularVelocity(heading,pitch,yawRate,rollRate,pitchRate);
  rendered.pose.r=shell.position;
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.from_DCM(shell.rotation);
  rendered.nLinks=0;
end FleetBoat;
