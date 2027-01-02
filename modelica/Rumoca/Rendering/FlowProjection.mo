// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package FlowProjection "Position and illuminate body-fixed flows and world-fixed impact clouds"
  model Visibility "Resolve the emission threshold once for both renderers"
    input Real power;
    output Real strength;
  equation
    strength=noEvent(if power>.001 then power else 0);
  end Visibility;

  model FlowBounds "Apply sampled drives to a FlowVolume in forward, up, starboard axes"
    input Real drive,gain,stopAt,distance,minEyeDistance;
    input Real forward,left,up,anchor,length,height,width;
    input Real lengthDrive,lengthGain,spreadDrive,spreadLimit,spreadGain;
    output Real strength,scaleX,scaleY,scaleZ,x,y,z;
  protected
    Real spread,smallest;
    Visibility emission(power=drive*gain);
  equation
    scaleX=length+lengthGain*lengthDrive;
    spread=spreadGain*min(spreadLimit,spreadDrive);
    scaleY=height+spread;
    scaleZ=width+spread;
    smallest=min(abs(scaleX),min(abs(scaleY),abs(scaleZ)));
    strength=noEvent(if stopAt<0 and distance>=minEyeDistance and smallest>1e-6
      then emission.strength else 0);
    x=forward-anchor*scaleX;
    y=up;
    z=-left;
  end FlowBounds;

  model ImpactBounds "Expanding flash or spray in world coordinates and its local ground plane"
    input Real crashTime,ditchTime,height,clock_s;
    input Real elapsed "Explicit age for a stopped simulation, negative to use the presentation clock";
    input Real sourceX,sourceY,sourceZ;
    output Real strength,age,water,diameter,vertical,x,y,z,floorY;
  protected
    Visibility emission(power=2.7*exp(-age*noEvent(if water>0 then 1.55 else .48)));
  equation
    age=noEvent(if crashTime<0 then 0 else if elapsed>=0 then elapsed else max(0,clock_s-crashTime));
    water=noEvent(if ditchTime>=0 then 1 else 0);
    diameter=5+21*(1-exp(-age*4))+3*age;
    vertical=diameter*noEvent(if water>0 then .48 else .8+.28*age);
    x=sourceX+age*1.6;
    y=sourceY+noEvent(if water>0 then -height+max(0,3*age*(2-age)) else 1.4+2.8*age);
    z=sourceZ;
    floorY=(sourceY-height-y)/vertical;
    strength=noEvent(if crashTime>=0 then emission.strength else 0);
  end ImpactBounds;

  model FlowLight "Cloud key light in the local east, up, south frame"
    input Real sunE,sunN,sunU,moonE,moonN,moonU;
    output Real x,y,z;
  protected
    EarthAtmosphere.KeyLight key(sunX=sunE,sunY=sunN,sunZ=sunU,
      moonX=moonE,moonY=moonN,moonZ=moonU,illumination=moonU);
  equation
    x=key.x;
    y=key.z;
    z=-key.y;
  end FlowLight;
  annotation(Documentation(info="<html>
<p><code>Visibility</code> suppresses emission strengths at or below 0.001. Compare the same
input power in both renderers before adjusting volume size or lighting to explain a missing
plume.</p>
</html>"));
end FlowProjection;
