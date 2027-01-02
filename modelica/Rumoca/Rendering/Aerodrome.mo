// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package Aerodrome "Estimated paved aeroways and paint from surveyed axes and outlines"
  model Profile "Local metres. A reference pair can be ordered against the mapped way"
    input Real runway,measuredWidth,span,bearing,firstNumber;
    output Real width,reverseOrder,centerWidth,pavementLift,paintLift;
    output Real verge "Clear ground in metres between pavement and the nearest tree crown";
  equation
    width = noEvent(if measuredWidth>0 then measuredWidth else
        if runway>0 then (if span>=1800 then 45 else 30) else 15);
    reverseOrder = noEvent(if cos((bearing-10*firstNumber)*0.017453292519943295)<0 then 1 else 0);
    centerWidth = min(0.22,0.025*width);
    pavementLift = 0.045;
    paintLift = 0.067;
    verge = noEvent(if runway>0 then max(24,width) else 2);
  end Profile;

  model Marking "Infer a paint class and crossing precedence from runway dimensions"
    input Real span,width,declaredLength;
    output Real detailed,priority,inset;
  equation
    // A surveyed pavement may include overruns beyond the tagged runway length.
    // In the absence of threshold observations, split a modest excess evenly.
    inset = noEvent(if declaredLength>0.8*span and declaredLength<0.99*span then
        (span-declaredLength)/2 else 0);
    detailed = noEvent(if width>=36 and span-2*inset>=1200 then 1 else 0);
    priority = 1000000*detailed+width*(span-2*inset);
  end Marking;

  model Stripe "One half of a runway, station inward from the landing threshold, offset to the right"
    input Real span,width,detailed,index;
    output Real count,station,offset,length,breadth;
  protected
    Real k,bars,gap,side,bar,aim,steps,pitch,firstDash,start;
  equation
    k = min(1,min(span/360,width/23));
    bars = noEvent(2*max(2,min(8,floor(width/7))));
    gap = 0.87*width/(bars+1);
    side = noEvent(if index-2*floor(index/2)<0.5 then -1 else 1);
    bar = noEvent(floor((index-4)/2));
    aim = min(327,0.24*span);
    firstDash = detailed*(4+bars);
    start = (48+60*detailed)*k;
    steps = noEvent(max(1,floor((0.5*span-start)/61+0.5)));
    pitch = (0.5*span-start)/steps;
    count = firstDash+steps;
    station = noEvent(if index>=firstDash then start+(index-firstDash+0.5)*pitch
        else if index<2 then span/4 else if index<4 then aim else 28.5*k);
    offset = noEvent(side*(if index>=firstDash then 0 else if index<2 then width/2-0.55*k
        else if index<4 then 0.30*width else (bar+1)*gap));
    length = noEvent(if index>=firstDash then 0.60*pitch else if index<2 then span/2 else 45*k);
    breadth = noEvent(if index>=firstDash then (0.38+0.27*detailed)*k else if index<2 then 0.7*k
        else if index<4 then min(6*k,0.14*width) else 0.52*gap);
  end Stripe;

  model Touchdown "Mirrored groups of short bars, leaving the aiming blocks and midpoint clear"
    input Real span,width,detailed,index;
    output Real count,station,offset,length,breadth;
  protected
    Real side,column;
  equation
    count = detailed*noEvent(if span>=1800 then 16 else if span>=1500 then 14 else 10);
    side = noEvent(if index-2*floor(index/2)<0.5 then -1 else 1);
    column = noEvent(floor(index/2)-(if index<6 then 0 else if index<10 then 3 else if index<14 then 5 else 7));
    station = 11+152.4*noEvent(if index<6 then 1 else if index<10 then 3 else if index<14 then 4 else 5);
    offset = side*(0.26+0.067*column)*width;
    length = 22;
    breadth = min(1.6,0.035*width);
  end Touchdown;

  model Extension "Arrow shafts and heads point towards the displaced threshold bar"
    input Real span,width,index;
    output Real count,station,offset,length,breadth,angle;
  protected
    Real arrows,pitch,k,row,part,side;
  equation
    arrows = noEvent(max(1,floor(span/52+0.5)));
    count = 1+3*arrows;
    pitch = span/arrows;
    k = min(1,min(pitch/40,width/12));
    row = noEvent(floor((index-1)/3));
    part = index-1-3*row;
    side = noEvent(if part<1 then 0 else if part<2 then -1 else 1);
    angle = noEvent(if index<1 then 0 else side*0.4);
    station = noEvent(if index<1 then span-1.5*k else (row+0.65)*pitch-(if part<1 then 8 else 2.76)*k);
    offset = noEvent(if index<1 then 0 else side*1.17*k);
    length = noEvent(if index<1 then 3*k else if part<1 then 16*k else 6*k);
    breadth = noEvent(if index<1 then 0.94*width else 0.65*k);
  end Extension;

  model Designator "Block stencil for runway digits and optional L, C or R suffix"
    input Real span,width,detailed,column,symbol,index "Symbols 0 to 9, then L, C and R";
    output Real station,offset,length,breadth,active;
  protected
    Real k,mask,bits,vertical,signX,signY,stroke;
  equation
    // Low to high bits are top, middle, bottom, upper left, upper right, lower left, lower right.
    mask = noEvent(if symbol<0.5 then 125 else if symbol<1.5 then 80 else
        if symbol<2.5 then 55 else if symbol<3.5 then 87 else if symbol<4.5 then 90 else
        if symbol<5.5 then 79 else if symbol<6.5 then 111 else if symbol<7.5 then 81 else
        if symbol<8.5 then 127 else if symbol<9.5 then 95 else if symbol<10.5 then 44 else
        if symbol<11.5 then 45 else 123);
    bits = noEvent(floor(mask/(2^index)));
    active = noEvent(bits-2*floor(bits/2));
    k = min(1,min(span/360,width/23));
    vertical = noEvent(if index>=3 then 1 else 0);
    signX = noEvent(if abs(symbol-1)<0.5 then 0 else if abs(index-3)<0.5 or abs(index-5)<0.5 then -1 else 1);
    signY = noEvent(if index<3 then 1-index else if index<5 then 0.5 else -0.5);
    stroke = 1.25*k;
    station = (noEvent(if symbol<10 then 15 else 39)+57*detailed+signY*8)*k;
    offset = (column*4.25 + vertical*signX*2.45)*k;
    length = noEvent(if vertical>0 then 8*k else stroke);
    breadth = noEvent(if vertical>0 then stroke else 4.9*k+stroke);
  end Designator;

  model Hold "Stop bars at a mapped hold point. Dashes face the runway"
    input Real width,index;
    output Real count,station,offset,length,breadth;
  protected
    Real steps,pitch,column;
  equation
    steps = noEvent(max(1,floor(width/1.8+0.5)));
    pitch = width/steps;
    count = 2+2*steps;
    column = noEvent(floor((index-2)/2));
    station = noEvent(0.55*(if index<2 then index-1.5 else index-2*floor(index/2)+0.5));
    offset = noEvent(if index<2 then 0 else (column+0.5)*pitch-width/2);
    length = 0.27;
    breadth = noEvent(if index<2 then width else pitch*0.55);
  end Hold;
  annotation(Documentation(info="<html>
<p><code>Profile</code> uses measured pavement width when available. Without that measurement
it estimates 30 m for a runway shorter than 1800 m and 45 m for a longer one, including the
threshold. These are scenery defaults.</p>
</html>"));
end Aerodrome;
