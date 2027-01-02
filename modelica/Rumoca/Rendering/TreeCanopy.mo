// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package TreeCanopy "Close-up deciduous trees in units of the measured crown radius and height"
  model Planting "Mapped grass, yards, parks and woodlands at one candidate stem"
    input Real cover "1 grass, 2 residential, 3 park, 4 wood, 5 airfield, 6 paved or wet";
    input Real primary "One regular stem candidate per stand square";
    input Real boundary "Distance to a mapped change of cover or the clear space beside a path or bank";
    input Real latitude,elevation,grade;
    input Real draw,age,kind,form "Independent deterministic samples in [0,1)";
    input Real canopy "Estimated height at the stem in metres, negative if unobserved";
    output Real lawn,accept,variant,height,radius;
  protected
    Real density,fringe,timberline,conifers,conifer,stand,prior;
  equation
    timberline=max(300,4300-68*max(0,abs(latitude)-25));
    lawn=noEvent(if cover>=1 and cover<=5 and grade<0.48 and elevation<timberline+380 then 1 else 0);
    fringe=min(1,max(0,(16-boundary)/4));
    prior=noEvent(if cover>3.5 then 0.42+0.50*primary
      elseif cover>2.5 then 0.055+0.495*fringe elseif cover>1.5 then 0.16*primary else 0);
    stand=min(1,max(0,(canopy-2)/9));
    density=noEvent(if cover>4.5 then 0 elseif canopy<0 then prior
      else stand*(0.84+0.16*primary));
    accept=noEvent(if draw<density and grade<0.7 and elevation<timberline then 1 else 0);
    conifers=min(0.98,max(0.05,(abs(latitude)-33)/35+max(0,elevation-500)/2200));
    conifer=noEvent(if kind<conifers then 1 else 0);
    variant=2*conifer+noEvent(if form<0.5 then 0 else 1);
    height=noEvent(if canopy>=0 then min(58,max(3.5,canopy*(0.97+0.16*age)))
      else (6+8*age)*(if cover>3.5 and cover<4.5 then 1.45 else 1)*(1+0.18*conifer));
    radius=min(8,height*(0.373-0.181*conifer)*(0.92+0.16*form));
  end Planting;

  model Margin "Half corridor plus clearance for road, rail, path, runway and taxiway"
    input Real role,width;
    output Real buffer;
    output Real edge "Grass reaches the verge. Stems need another crown radius";
  protected
    Real fallback,clearance;
  equation
    fallback=noEvent(if role<1.5 then 24 elseif role<2.5 then 12 elseif role<3.5 then 8
      elseif role<4.5 then 3 elseif role<5.5 then 46 elseif role<6.5 then 20 else 0);
    clearance=noEvent(if role<3.5 then 5 elseif role<4.5 then 2 elseif role<5.5 then 60 elseif role<6.5 then 14 else 5);
    buffer=max(width,fallback)/2+clearance;
    edge=max(width,fallback)/2+noEvent(if role>6.5 then 2 else 0);
  end Margin;

  model Clearance "Keep branches off structures while allowing short trees below elevated spans"
    input Real along,across "Stem position in the structure's local horizontal frame";
    input Real halfLength,halfWidth,lower,upper "Solid footprint and vertical interval";
    input Real ground,height,radius "Local ground elevation and inferred tree dimensions";
    output Real overlaps;
  protected
    Real dx,dy,reach;
  equation
    dx = max(0,abs(along)-halfLength);
    dy = max(0,abs(across)-halfWidth);
    reach = noEvent(if upper<ground+0.32*height then 0.15*radius+0.08 else radius);
    overlaps = noEvent(if ground<=upper and ground+height>=lower and dx*dx+dy*dy<=reach*reach then 1 else 0);
  end Clearance;

  model Conifer "Taper and whorls in measured crown units for lodgepole pine and spruce"
    input Real species,form,index,twig;
    output Real count,level,radius,bearing,drop;
    output Real spread,rise,skirt,sweep,red,green,blue;
    output Real buds,budOffset,budAngle,budLength,budWidth,budLift;
    output Real shoulder,crest,overhang,underside;
  protected
    Real spruce,rank,phase,vigor,base,habit,light,age,turn;
  equation
    spruce = noEvent(if species>1.5 then 1 else 0);
    count = 90+42*spruce;
    rank = index/(count-1);
    phase = sin(1.731*index+17*form+sin(2.13*index));
    vigor = cos(17.63*index+5*form+1.7*phase);
    habit = cos(2.1*form+spruce);
    base = 0.34-0.17*spruce+(0.079-0.042*spruce)*habit;
    level = base+(0.982-base)*rank+0.016*phase*(1-rank);
    // Lower spruce limbs hang down, upper shoots turn towards the leader.
    age = 1-rank;
    radius = (0.86+0.16*vigor+0.07*sin(23*rank+form))*(0.043+age^(0.57+0.25*spruce+0.06*habit))
      *(1-0.29*(1-spruce)*cos(5.5*rank));
    bearing = index*2.39996323+form*0.57+0.29*phase;
    drop = (0.021+0.067*spruce-0.105*rank+0.045*phase)*radius;
    // A distant spray represents a pair of neighbouring limbs.
    spread = (0.61+0.09*vigor)*radius+0.072;
    rise = 0.024+(0.097+0.017*phase)*radius;
    skirt = 0.018+(0.042+0.019*spruce)*radius;
    sweep = 0.23*radius*sin(13*index+form);
    shoulder = 0.21+0.079*phase;
    crest = 0.63+0.086*vigor;
    overhang = rise*(0.38+0.19*phase);
    underside = 0.65+0.12*vigor;
    light = (0.68+0.34*rank+0.12*phase)*(0.96+0.085*habit);
    red = (0.18-0.036*spruce)*light;
    green = (0.32-0.04*spruce)*light;
    blue = (0.109+0.063*spruce)*light;
    buds = 10;
    turn = sin(2.84*twig+phase);
    budOffset = 0.1+0.085*twig;
    budAngle = bearing+0.94*turn;
    budLength = (0.31+0.067*turn)*radius+0.041;
    budWidth = 0.23*radius+0.058;
    budLift = (0.035-0.038*spruce+0.053*turn)*radius+0.012;
  end Conifer;

  model Growth "Successive forks of a whorled crown, indexed from zero"
    input Real form,limb,fork,bud,spray;
    output Real limbs,forks,buds,sprays,joinFraction;
    output Real tipX,tipY,tipZ,forkX,forkY,forkZ,budX,budY,budZ;
    output Real azimuth,pitch,length,width,light;
  protected
    Real t,angle,radius,depth,side,turn,bend,phase,rank;
  equation
    limbs=19;
    forks=5;
    buds=4;
    sprays=4;
    t=(limb+0.65)/limbs;
    depth=noEvent(if form < 0.5 then 0.56 elseif form < 1.5 then 0.72
      elseif form < 2.5 then 0.65 else 0.48);
    joinFraction=0.88-0.83*t;
    angle=2.399963*limb+1.72*form;
    radius=0.39*sqrt(max(0,1-(1-1.89*t)^2))*(1+0.15*sin(8*t+form));
    tipX=radius*cos(angle);
    tipY=0.83-0.53*t*depth;
    tipZ=radius*sin(angle);
    side=(fork-2)/2;
    turn=angle+side*1.47;
    forkX=tipX+0.21*cos(turn);
    forkY=tipY+0.055*cos(fork*2.7+0.5*limb);
    forkZ=tipZ+0.21*sin(turn);
    bend=turn+1.91*bud-2.1;
    budX=forkX+0.133*cos(bend);
    budY=forkY+0.078*sin(2.84*bud+fork);
    budZ=forkZ+0.133*sin(bend);
    rank=3.1*limb+0.6*fork+2.84*bud;
    phase=rank+1.56*spray;
    azimuth=bend+phase;
    pitch=0.74*sin(phase)+0.14;
    length=0.182+0.037*sin(6.2*phase);
    width=0.89*length;
    light=(0.92+0.17*cos(2.4*phase))*(1.13-0.35*t);
  end Growth;

  model Needles "A tapered evergreen shoot and its denser clustered counterpart"
    input Real u,v,detail;
    output Real red,green,blue,alpha;
  protected
    Real y,x,d,axis,a,row,t,extent,edge,twig,light;
  equation
    y=1-v;
    x=u-0.5-0.018*sin(8*y)*sin(3.14159265*y);
    d=abs(x);
    axis=y-d*(0.44+0.12*sin(5*y))+0.21*d*d;
    a=axis*(31-11*detail)+0.25*noEvent(if x<0 then -1 else 1);
    row=noEvent(floor(a+0.5));
    t=abs(a-row);
    extent=(0.46+0.054*sin(13.91*row))*(1-0.6*detail*axis*axis);
    edge=0.46-0.18*d/extent+0.082*cos(136*x+7*row)-0.056*detail;
    twig=noEvent(if d<0.018*(1-0.66*y) then 1 else 0);
    alpha=noEvent(if axis>0 and d<extent and t<edge then 1 else twig);
    light=0.74+0.10*y+0.09*cos(16.3*row)+0.07*sin(203*x+row)+0.056*cos(27*t);
    red=noEvent(if twig>0 then 0.68 else 0.93*light);
    green=noEvent(if twig>0 then 0.60 else light);
    blue=noEvent(if twig>0 then 0.38 else 0.91*light);
  end Needles;

  model Leaf "An isolated pointed leaflet with a midrib, veins and a toothed edge"
    input Real u,v,index;
    output Real alpha,red,green,blue;
  protected
    Real x,y,side,p,q,row,dx,dy,edge,vein,light,stem;
  equation
    x=u-0.5;
    y=1-v;
    row=0.5*(index-1-2*noEvent(floor((index-1)/2)));
    side=1-4*row;
    dx=x*side;
    dy=y-0.095-0.206*noEvent(floor((index-1)/2))-0.045*row;
    p=noEvent(if index < 0.5 then (y-0.65)/0.34 else (0.86*dx+0.51*dy)/0.484);
    q=noEvent(if index < 0.5 then x/0.107 else (0.86*dy-0.51*dx)/0.094);
    edge=sin(3.14159265*p)*(1+0.05*cos(61*p));
    stem=noEvent(if abs(x)<0.009 and y<0.78 then 1 else 0);
    alpha=noEvent(if p>0 and p<1 and abs(q)<edge then 1 else stem);
    vein=noEvent(if abs(q)<0.035 then 0.19 else 0.054*max(0,cos(51*p-6*abs(q))));
    light=0.76+0.15*p+vein-0.12*q+0.035*cos(8*index);
    red=noEvent(if stem > 0 then 0.73 else 0.90*light);
    green=noEvent(if stem > 0 then 0.58 else light);
    blue=noEvent(if stem > 0 then 0.25 else 0.65*light);
  end Leaf;
  annotation(Documentation(info="<html>
<p>The planting test combines mapped cover, grade and elevation. Its estimated timberline
falls with absolute latitude beyond 25 degrees and has a lower limit of 300 m. Treat the
resulting tree positions as scenery.</p>
</html>"));
end TreeCanopy;
