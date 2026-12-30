// SPDX-License-Identifier: Apache-2.0
within Rumoca.Marine.Sailing;
model RacerContacts "One racer's sampled hull contacts and reactions on shared marks"
  parameter Real markPeriod(unit="s",min=Modelica.Constants.small)=Rumoca.Simulation.Systems.contactTick;
  parameter Real peerPeriod(unit="s",min=Modelica.Constants.small)=2*Rumoca.Simulation.Systems.contactTick;
  parameter Real rank;
  parameter Real stations[7],widths[7],offset;
  input Real track[9],state[11],traffic[2,9],trafficTilt[2,2];
  input Real marks[3,2],level[3,3],drift[3,2],rates[3,3],wireStiffness,wireDamping;
  discrete output Real hit[2](each start=0,each fixed=true);
  discrete output Real markWrench[3,12](each start=0,each fixed=true);
  output Real load[3];
protected
  Real pose[7]=track[2:8];
  Real tilt[2]=state[3:4];
  discrete Real force[3](each start=0,each fixed=true);
equation
  when sample(0,peerPeriod) then
    if track[1]>.5 then
      (force,hit)=HullContact.contactWrench(pre(pose),traffic,1,pre(tilt),trafficTilt,rank);
    else
      force=zeros(3);
      hit=zeros(2);
    end if;
  end when;
  when sample(0,markPeriod) then
    markWrench=if track[1]>.5 then MarkContact.markContacts(track[2],track[3],state,stations,widths,offset,marks[:,1],marks[:,2],
      level,drift,rates,3,zeros(4,7),wireStiffness,wireDamping) else zeros(3,12);
  end when;
  load=force+{sum(markWrench[:,1]),sum(markWrench[:,2]),sum(markWrench[:,6])};
end RacerContacts;
