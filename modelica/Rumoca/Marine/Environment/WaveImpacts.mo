within Rumoca.Marine.Environment;
package WaveImpacts "Relative water entry at fixed or moving surfaces"
  connector Port "Water entry at a fixed or moving contact point"
    extends Rumoca.Simulation.Core.PartialComponent(version=1);
    output Real point[3] "World contact site [m]";
    output Real enabled "Enable water entry detection at this site for values of 0.5 or higher";
    annotation(Documentation(info="<html><p>Register a contact point in world coordinates. While the site is enabled, the wave impact system compares its height with the local sea surface to detect water entry. Each site keeps its own history.</p></html>"));
  end Port;

  connector Slot "Wave impact system input for a single contact point"
    extends Rumoca.Simulation.Core.PartialComponent(version=1);
    input Real point[3];
    input Real enabled;
    annotation(Documentation(info="<html>
<p>The wave impact system reads one world contact point and its enable signal per slot. Pair the point with the local water level at the same index. Disabling the site clears its crossing history.</p>
<p>Connect to <a href=\"modelica://Rumoca.Marine.Environment.WaveImpacts.Port\">Port</a>.</p>
</html>"));
  end Slot;

  model Sites "Attach contact sites to a body frame or directly to the world frame"
    parameter Integer n;
    parameter Real offsets[n,3];
    input Real origin[3],axes[3,3],enabled;
    Port contacts[n];
  equation
    for i in 1:n loop
      contacts[i].point=origin+transpose(axes)*offsets[i,:];
      contacts[i].enabled=enabled;
    end for;
  end Sites;

  function crossing "Latch the latest dry-to-wet entry so a slower observer can consume it once"
    input Real previous[7],point[3],level,enabled,t,dt;
    output Real next[7] "Clearance, armed, impact time, closing speed, impact ENU";
  protected
    Real gap,rate;
  algorithm
    gap:=point[3]-level;
    rate:=(previous[1]-gap)/dt;
    next:=previous;
    next[1]:=gap;
    if enabled<.5 then
      next[2:7]:=zeros(6);
    elseif gap>.025 then
      next[2]:=1;
    elseif gap<=0 and previous[2]>.5 then
      next[2]:=0;
      if rate>.22 and (previous[4]<=0 or t-previous[3]>=.38) then
        next[3:7]:={t,rate,point[1],point[2],level};
      end if;
    end if;
  end crossing;

  function detectEntries
    input Real previous[:,:],points[:,3],level[:],active[:],t,dt;
    output Real history[size(previous,1),7];
  algorithm
    for i in 1:size(previous,1) loop
      history[i,:]:=crossing(previous[i,:],points[i,:],level[i],active[i],t,dt);
    end for;
  end detectEntries;

  model System "One independent impact history per registered site"
    parameter Integer n;
    parameter Real dt=.05;
    Slot sites[n];
    input Real level[n] "Incident sea at each site, including local waves [m]";
    discrete output Real events[n,7](each start=0,each fixed=true);
    Real points[n,3],active[n];
  equation
    for i in 1:n loop
      points[i,:]=sites[i].point;
      active[i]=sites[i].enabled;
    end for;
    when sample(0,dt) then
      events=detectEntries(pre(events),points,level,active,time,dt);
    end when;
  end System;
end WaveImpacts;
