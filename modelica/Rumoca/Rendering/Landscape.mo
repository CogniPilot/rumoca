// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package Landscape "Classified mountain and forest terrain in a local survey frame"
  model Grade "Keep dry land and seabed on opposite sides of the sea plane"
    input Real terrain,margin,level;
    input Real coast "0 missing, 1 mapped land, 2 mapped ocean";
    input Real spacing "Ground sample interval in metres";
    output Real height;
  protected
    Real t,diagonal,land,bed,graded;
  equation
    // All three corners of every triangle supporting pavement must be level.
    diagonal = spacing*sqrt(2);
    t = min(1,max(0,(margin-max(130,diagonal))/170));
    land = max(1.5,terrain);
    bed = min(-4,terrain);
    graded = level+(land-level)*t*t*(3-2*t);
    // Do not blend the submerged bed through zero on the outer shoulder.
    height = noEvent(if margin<=diagonal then level
        elseif coast>1.5 or (coast<0.5 and terrain<=0.1 and margin>130) then bed
        else graded);
  end Grade;

  model InlandWater "Local channels over the terrain lattice, below the paved deck"
    input Real river;
    output Real lift,speed,shelter,red,green,blue;
  equation
    lift=0.045;
    speed=0.65*river;
    shelter=0.86-0.12*river;
    red=0.035;
    green=0.16;
    blue=0.21;
  end InlandWater;

  model Cover "Linear rock, scree, understory and meadow tints for a neutral detail map"
    input Real elevation,normalY,normalSouth,timberline;
    input Real measured,r,g,b "Optional multispectral evidence in 8-bit RGB";
    input Real field,broken,grain "World-aligned variation at successively finer scales";
    output Real red,green,blue;
  protected
    Real exposure,above,steep,veg,pale,forest,rock,light,dry,meadow;
  equation
    exposure = 0.48*normalSouth+field-0.5;
    above = min(1,max(0,(elevation-timberline+115+140*exposure+77*(broken-0.5))/215));
    steep = min(1,max(0,(0.934-normalY+0.07*(broken-0.5))/0.19));
    veg = min(1,max(0,(g-r+4)/18))*min(1,max(0,(g-b+4)/21));
    pale = measured*min(1,max(0,((r+g+b)/3-104)/52))*(1-veg);
    forest = (1-above)*(1-steep)*((1-measured)*(0.65-0.33*exposure)
        +measured*min(1,max(0,(144-g)/57))*max(veg,min(1,max(0,(89-g)/49))));
    rock = max(max(above,steep),pale);
    dry = min(1,max(0,0.42+exposure+0.36*(broken-0.5)));
    light = (0.93+0.22*exposure+0.29*(broken-0.5)+0.21*(grain-0.5))*(1-0.12*steep);
    meadow = 1-forest;
    red = light*((1-rock)*(0.098+meadow*(0.117+0.163*dry))+rock*(0.51+0.09*dry));
    green = light*((1-rock)*(0.155+meadow*(0.186+0.036*dry))+rock*(0.50+0.051*dry));
    blue = light*((1-rock)*(0.081+meadow*(0.028+0.023*dry))+rock*(0.472+0.027*dry));
  end Cover;

  model Grain "Weathered stones and soil, with seamless octave samples in [-1,1]"
    input Real grain,stone,layer,pebble;
    output Real tone,relief,roughness;
  protected
    Real joint,aggregate;
  equation
    joint = max(0,1-abs(stone+0.27*layer+0.085*pebble)*9);
    aggregate = min(1,max(0,0.5+1.7*pebble+0.36*grain));
    tone = min(1,max(0,0.72+0.065*stone+0.042*layer+0.17*grain+0.105*aggregate-0.119*joint));
    relief = 0.34*stone+0.22*layer+0.31*aggregate+0.15*grain-0.24*joint;
    roughness = min(1,0.95-0.18*aggregate+0.054*grain+0.05*joint);
  end Grain;

  model Normal "Tangent-space gradient of the periodic detail relief"
    input Real west,east,north,south;
    output Real x,y,z;
  equation
    z = 1/sqrt(1+(west-east)^2+(north-south)^2);
    x = (west-east)*z;
    y = (north-south)*z;
  end Normal;
  annotation(Documentation(info="<html>
<p><code>Grade</code> keeps inland terrain and the seabed on opposite sides of the sea plane.
Grid spacing affects the transition near the coast, so compare shoreline profiles at the same
resolution.</p>
</html>"));
end Landscape;
