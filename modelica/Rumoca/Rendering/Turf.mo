// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package Turf "Short clumps rooted in surveyed lawns"
  constant Real reach=6 "Full retraction distance in metres";
  constant Real size=3 "Side of a streaming patch in metres";
  constant Real palette=256;

  model Window "A halo keeps newly requested patches below the visible horizon of the blades"
    input Real eyeX,eyeY,eyeZ;
    output Real tileX,tileY,tileZ,side,span,radius,steps,styles,leaves,margin;
    output Real newPatches "Maximum newly sampled squares per display update";
  equation
    tileX=noEvent(floor(eyeX/size));
    tileY=noEvent(floor(eyeY/size));
    tileZ=noEvent(floor(eyeZ/size));
    side=size;
    span=reach;
    radius=noEvent(ceil(reach/size));
    steps=34;
    styles=palette;
    leaves=3;
    margin=.055;
    newPatches=2;
  end Window;

  model Plant "Integer cell coordinates select a reproducible clump and its subcell offsets"
    input Real column,row;
    output Real offsetX,offsetZ,style;
  protected
    Real h,a,b,c;
  equation
    h=column*17239+row*39631;
    a=h-65521*noEvent(floor(h/65521));
    b=a*(a+179);
    c=b-65521*noEvent(floor(b/65521));
    offsetX=.04+.92*(c/65521);
    offsetZ=.04+.92*(c*43/65521-noEvent(floor(c*43/65521)));
    style=noEvent(floor(palette*(c*251/65521-floor(c*251/65521))));
  end Plant;

  model Blade "A fan of tapered bent blades with darker basal sheaths"
    input Real style,leaf;
    output Real baseX,baseZ,edgeX,edgeZ,midX,midZ,tipX,tipZ;
    output Real height,stiffness,normalX,normalY,normalZ,red,green,blue;
    output Real baseGain,midGain,tipGain,waist,knee;
  protected
    Real phase,s,c,spread,arc,width,draw,flush,gold,seed;
  equation
    seed=style*3+leaf;
    phase=2.39996323*style+leaf*2.12+.45*sin(3.82*seed);
    s=sin(phase);
    c=cos(phase);
    draw=.5+.5*sin(41.18*style+2.1);
    flush=.5+.5*sin(30.72*seed);
    gold=max(0,sin(5.71*style+.17*leaf))^8;
    height=(.038+.060*draw^2)*(.68+.60*flush);
    stiffness=.44+.46*(1-flush);
    spread=.003+.009*flush;
    arc=height*(.24+.66*flush);
    width=.0018+.0024*draw;
    baseX=c*spread;
    baseZ=s*spread;
    edgeX=-s*width;
    edgeZ=c*width;
    midX=baseX+.24*c*arc;
    midZ=baseZ+.24*s*arc;
    tipX=baseX+c*arc;
    tipZ=baseZ+s*arc;
    normalX=-.42*c;
    normalY=.9075;
    normalZ=-.42*s;
    red=.095+.076*draw+.098*gold;
    green=.169+.105*draw-.021*gold;
    blue=.020+.018*flush;
    baseGain=.49;
    midGain=.92;
    tipGain=1.29;
    waist=.71;
    knee=.62;
  end Blade;
  annotation(Documentation(info="<html>
<p>The ground cover streams in patches 3 m on a side, with a retraction distance of 6 m.
Integer cell coordinates keep the clump pattern tied to the lawn as the view moves.</p>
</html>"));
end Turf;
