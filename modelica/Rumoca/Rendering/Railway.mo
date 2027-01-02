// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package Railway "Track and passenger facilities from mapped railway ways and areas"
  model Section "Cross section in metres, measured perpendicular to a track or platform axis"
    input Real gaugeMM,platform,bridge,measuredWidth;
    output Real offset,halfTop,toe,lift,depth,tiePitch,tieHalf,tieWidth,head,railHeight;
    output Real warning,pierPitch,resolution;
  protected
    Real gauge;
  equation
    gauge = noEvent(if gaugeMM>=500 and gaugeMM<=2200 then gaugeMM/1000 else 1.435);
    head = 0.072;
    offset = (gauge+head)/2;
    tieHalf = offset+0.55;
    tiePitch = 0.63;
    tieWidth = 0.23;
    railHeight = 0.162;
    halfTop = noEvent(if platform>0.5 then (if measuredWidth>0 then measuredWidth/2 else 1.20)
      else tieHalf+0.30);
    toe = halfTop+0.47*(1-platform)*(1-bridge);
    lift = noEvent(if platform>0.5 then 0.38 else 0.16);
    depth = noEvent(if bridge>0.5 then 1.20 elseif platform>0.5 then 0.93 else 0.65);
    warning = 0.18;
    pierPitch = 29;
    resolution = noEvent(if platform>0.5 then 2.5 elseif bridge>0.5 then 8 else 4);
  end Section;

  model Station "Bays, roof overhang, canopy and sign scaled to the measured shell"
    input Real length,width,height,shelter;
    output Real bays,overhang,rise,hip,awning,projection,panel,letterBand,post;
  equation
    bays = noEvent(max(2,floor(length/(4.1+0.8*shelter)+0.5)));
    overhang = min(width*0.12,0.86-0.65*shelter);
    rise = min(0.24*height,0.18*width);
    hip = min(0.36*length,0.46*width)*(1-shelter);
    awning = min(3.32,0.64*height);
    projection = min(1.72,0.21*width);
    panel = min(length*0.7,9.5);
    letterBand = min(height*0.16,1.05);
    post = min(0.31,width*0.074);
  end Station;
  annotation(Documentation(info="<html>
<p>Pass track gauge to <code>Section</code> in millimetres. Values from 500 through 2200 are
converted to metres. Outside that range the section uses a 1.435 m gauge.</p>
</html>"));
end Railway;
