// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation.Robotics;
partial model SwimmerSystem "Autonomous swimmer with depth sensing and peer avoidance"
  extends SeabedSystem(final nSites=1);
  extends SwimmingCommands(patrol=1);
  output Real swimmingVelocity[3] "ENU ground velocity";
  input Real heading "Yaw counterclockwise from east";
protected
  Real avoidance[4]=if nBodies>0 then noEvent(steer(sites[1,:],swimmingVelocity,heading,bodies)) else zeros(4)
    "Preferred correction in ENU and urgency, independent of contact forces";

  function steer "Anticipate encounters with nearby body envelopes"
    input Real position[3],velocity[3],yaw,rows[:,8];
    output Real correction[4];
  protected
    Real d[3],forward[2],port[2],horizon,radius,distance,strength,side;
  algorithm
    forward:={cos(yaw),sin(yaw)};
    port:={-forward[2],forward[1]};
    correction:=zeros(4);
    for i in 1:size(rows,1) loop
      if min(rows[i,4:6])>0 then
        d:=position-rows[i,1:3];
        radius:=6+max(rows[i,4:5]);
        side:=if port*d[1:2]>=0 then 1 else -1;
        horizon:=max(0,min(2,-(d*velocity)/max(.02,velocity*velocity)));
        d:=d+horizon*velocity;
        distance:=sqrt(d[1]^2+d[2]^2+2.25*d[3]^2);
        strength:=max(0,1-distance/radius);
        correction[1:2]:=correction[1:2]+strength*(d[1:2]/max(.6,distance)+side*.85*port);
        correction[3]:=correction[3]+strength*(if d[3]>0 then 1 else -1);
        correction[4]:=max(correction[4],strength);
      end if;
    end for;
  end steer;
end SwimmerSystem;
