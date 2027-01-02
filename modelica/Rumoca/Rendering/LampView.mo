// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package LampView "Shared visual response of lamps, flares and directed illumination"
  model BeamPose "Steer a lamp in forward, port, up axes and compute its luminous intensity"
    input Real azimuth,dip,pan,tilt,angle,core;
    input Real power,intensity,red,green,blue;
    output Real forward,left,up,outerCos,innerCos,r,g,b;
  protected
    Real heading,down,candela;
  equation
    heading = azimuth + pan;
    down = dip - tilt;
    forward = cos(heading)*cos(down);
    left = sin(heading)*cos(down);
    up = -sin(down);
    outerCos = cos(angle);
    innerCos = cos(core);
    candela = max(0,power)*intensity;
    r = red*candela;
    g = green*candela;
    b = blue*candela;
  end BeamPose;

  model LensPower "Couple the lens material to its visible halo"
    input Real power,emission,opacity;
    output Real intensity,alpha;
  equation
    intensity = max(0,power)*emission;
    alpha = max(0,power)*opacity;
  end LensPower;

  model RoadSignals "Road lighting switch, independent stop and reversing lights"
    input Real mode "Zero-based position in the driving panel";
    input Real sunUp "Vertical component of the unit direction towards the Sun";
    input Real brake,gear;
    output Real beam,position,daytime,stop,reverse;
  protected
    Real automatic,dusk;
  equation
    automatic = noEvent(if abs(mode) < 0.5 then 1 else 0);
    // Switch to dipped beams when the urban lights begin their dusk transition.
    dusk = noEvent(if sunUp < 0.065 then 1 else 0);
    beam = noEvent(if mode > 3.5 then 2 else if mode > 2.5 then 1 else automatic*dusk);
    position = noEvent(if beam > 0 or abs(mode-2) < 0.5 then 1 else 0);
    daytime = automatic*(1-dusk);
    stop = noEvent(if brake >= 0.025 then 1 else 0);
    reverse = noEvent(if gear < 0 then 1 else 0);
  end RoadSignals;

  model RoadOptics "Road lens emission and paired headlamp alignment"
    input Real beam,position,daytime,stop,reverse;
    output Real Headlights,DaytimeRunningLights,TailLights,BrakeLights,ReverseLights;
    output Real LeftIndicators,RightIndicators;
    output Real intensity(unit="cd"),reach(unit="m"),angle(unit="rad"),penumbra,decay;
    output Real forward(unit="m"),drop(unit="m"),outerCos,innerCos;
  equation
    Headlights = noEvent(if beam > 1.5 then 5 else if beam > 0 then 3 else 0);
    DaytimeRunningLights = noEvent(if daytime > 0 then 1.8 else 0.55*position);
    TailLights = 0.9*position;
    BrakeLights = 3.3*stop;
    ReverseLights = 2.4*reverse;
    LeftIndicators = 0;
    RightIndicators = 0;
    intensity = noEvent(if beam > 1.5 then 650 else if beam > 0 then 340 else 0);
    reach = noEvent(if beam > 1.5 then 85 else 48);
    angle = 0.39269908169872414;
    penumbra = 0.55;
    decay = 2;
    forward = noEvent(if beam > 1.5 then 32 else 20);
    drop = noEvent(if beam > 1.5 then 0.7 else 1.05);
    outerCos = cos(angle);
    innerCos = cos(angle*(1-penumbra));
  end RoadOptics;

  model Glow "Piecewise radial response at a texel centre"
    input Real column,row,size;
    output Real alpha;
  protected
    Real x,y,radius;
  equation
    x = (2*column + 1)/size - 1;
    y = (2*row + 1)/size - 1;
    radius = sqrt(x*x+y*y);
    alpha = noEvent(if radius < 0.15 then 1 - 0.38*radius/0.15
      else if radius < 0.4 then 0.62 - 0.48*(radius-0.15)/0.25
      else max(0,0.14*(1-radius)/0.6));
  end Glow;
  annotation(Documentation(info="<html>
<p><code>BeamPose</code> combines the fixed mounting angles with the movable head. Heading
adds pan to azimuth and downward angle subtracts tilt from dip. Specify angles in radians in
the forward, port and up frame.</p>
</html>"));
end LampView;
