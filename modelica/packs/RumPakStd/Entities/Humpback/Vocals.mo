// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humpback;
package Vocals "Nearby submerged calls and surface events"
  model Settings
    parameter String libraryModel="Entities.Humpback.Plant";
    parameter Real slapRange=65;
    parameter String clips[2]={"call-1.opus","call-2.opus"};
    parameter Real range=70,gainTime=.14,panTime=.11,toneTime=.15,refresh=.06,retry=3;
    parameter String exhale="spout",entry="impact";
  end Settings;
  model Mix
    input Real distance,depth,running,limit;
    output Real gain,cutoff,wet;
  protected
    Real margin;
  equation
    wet=noEvent(if running>.5 and depth>0 and distance<limit then 1 else 0);
    margin=max(0,min(1,(limit-distance)/20));
    gain=noEvent(if wet>.5 then .80*min(1,depth/.5)*margin/(1+(distance/20)^2) else 0);
    cutoff=max(800,4200-43*distance);
  end Mix;
  model Pause
    input Real clipNumber;
    output Real seconds;
  equation
    seconds=4+sin(clipNumber*2.4);
  end Pause;
  model Events
    input Real timeStep,breath,previousBreath,entryStep,entrySpeed;
    output Real exhale,impact;
  equation
    exhale=noEvent(if timeStep>0 and breath>=0 and (previousBreath<0 or breath<previousBreath) then 1 else 0);
    impact=noEvent(if entryStep>0 and entrySpeed>1.2 then min(1.5,entrySpeed/3) else 0);
  end Events;
  model Slap
    input Real distance,reach,wet,strength,variant;
    output Real rate,tone,gain;
  equation
    rate=.69+.16*(variant-1);
    tone=8600*(1-wet)+1250*wet;
    gain=1.1*(1-.35*wet)*min(1,strength)/(1+distance/13)*(1-distance/reach);
  end Slap;
  model Noise
    input Real distance,wet,strength,impact;
    output Real length,cutoff,finalTone,quality,peak,attack,decay,decayTime;
  equation
    length=noEvent(if impact>.5 then 2.35 else 1.05);
    cutoff=noEvent((if impact>.5 then 1600 else 2300)*(if wet>.5 then .32 else 1));
    finalTone=noEvent(cutoff*(if impact>.5 then .16 else .48));
    quality=noEvent(if impact>.5 then .68 else .86);
    peak=noEvent(strength*(if impact>.5 then 1.65 else .95)/(1+distance/18));
    attack=noEvent(if impact>.5 then .055 else .045);
    decay=noEvent(if impact>.5 then 0 else max(.001,peak*.22));
    decayTime=.29;
  end Noise;
  annotation(Documentation(info="<html>
<p><code>Mix</code> requires an active simulation, positive depth and a distance strictly
below the limit. At the surface or exactly at the range limit the gain is zero.</p>
</html>"));
end Vocals;
