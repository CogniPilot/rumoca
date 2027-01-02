// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package VehicleFleet "Kinematic car actors and parked instances in a shared road frame"
  model RunningGear "Half-track envelope and axle stations in metres"
    input Real style "0 sedan, 1 crossover, 2 pickup, 3 hatchback, 4 school bus";
    output Real halfWidth,halfLength,axle,radius;
  equation
    halfWidth=noEvent(if style<0.5 then 0.91 elseif style<1.5 then 0.95
      elseif style<2.5 then 0.99 elseif style<3.5 then 0.855 else 1.20);
    halfLength=noEvent(if style<0.5 then 2.28 elseif style<1.5 then 2.32
      elseif style<2.5 then 2.61 elseif style<3.5 then 1.97 else 5.05);
    axle=noEvent(if style<0.5 then 1.39 elseif style<1.5 then 1.43
      elseif style<2.5 then 1.59 elseif style<3.5 then 1.24 else 3.18);
    radius=noEvent(if style<0.5 then 0.332 elseif style<1.5 then 0.355
      elseif style<2.5 then 0.387 elseif style<3.5 then 0.305 else 0.505);
  end RunningGear;

  model Actor "Persistent route identity, road contact rotation and distance-selected geometry"
    input Real id,eyeX,eyeY,eyeZ,x,y,z,travel,sunUp;
    output Real style,level,roll,lights;
  protected
    Real sampleId,distance2,turns;
    RunningGear gear(style=style);
  equation
    sampleId=noEvent(floor(id*1.61803398875));
    style=sampleId-3*noEvent(floor(sampleId/3));
    distance2=(eyeX-x)^2+(eyeY-y)^2+(eyeZ-z)^2;
    level=noEvent(if distance2<42^2 then 0 elseif distance2<155^2 then 1 else 2);
    // The nose is -Z, so a rolling wheel rotates about -X.
    turns=travel/(6.283185307179586*gear.radius);
    roll=-6.283185307179586*(turns-noEvent(floor(turns)));
    lights=min(1,max(0,(0.16-sunUp)/0.2));
  end Actor;

  model Coachwork "Eight successive horizontal sections from undertray to crown"
    input Real style,level,index;
    output Real width,y,nose,tail,corner,shade,panes;
  protected
    RunningGear gear(style=style);
    Real w,l,belt,roof,hood,cab,screen,rear,utility,truck;
  equation
    w=gear.halfWidth;
    l=gear.halfLength;
    utility=noEvent(if style>0.5 and style<2.5 then 1 else 0);
    truck=noEvent(if style>1.5 and style<2.5 then 1 else 0);
    belt=noEvent(if style<0.5 then 0.89 elseif style<1.5 then 1.01 elseif style<2.5 then 1.13 else 0.85);
    roof=noEvent(if style<0.5 then 1.43 elseif style<1.5 then 1.70 elseif style<2.5 then 1.84 else 1.47);
    hood=-l+0.95+0.18*truck;
    screen=hood+0.69-0.16*utility;
    cab=noEvent(if truck>0 then 0.80 elseif style<0.5 then l-0.51 else l-0.30);
    rear=cab-noEvent(if style<0.5 then 0.64 elseif truck>0 then 0.075 else 0.24);
    width=w-noEvent(if index<0.5 then 0.15 elseif index<1.5 then 0.035
      elseif index<2.5 then 0.008 elseif index<3.5 then 0 elseif index<4.5 then 0.052
      elseif index<5.5 then 0.075 elseif index<6.5 then 0.21-0.055*utility else 0.32-0.065*utility);
    y=noEvent(if index<0.5 then 0.17+0.055*utility elseif index<1.5 then 0.33+0.054*utility
      elseif index<2.5 then 0.46+0.067*utility elseif index<3.5 then belt-0.11
      elseif index<4.5 then belt elseif index<5.5 then belt+0.012
      elseif index<6.5 then roof-0.063 else roof);
    nose=noEvent(if index<0.5 then -l+0.18 elseif index<1.5 then -l+0.058
      elseif index<2.5 then -l elseif index<3.5 then -l+0.052 elseif index<4.5 then -l+0.29
      elseif index<5.5 then hood elseif index<6.5 then screen else screen+0.162);
    tail=noEvent(if index<0.5 then l-0.16 elseif index<1.5 then l-0.047
      elseif index<2.5 then l elseif index<3.5 then l-0.018 elseif index<4.5 then l-0.075
      elseif index<5.5 then cab elseif index<6.5 then rear else rear-0.128);
    corner=noEvent(if index<4.5 then 0.196-0.11*truck else 0.085);
    shade=noEvent(if index<2.5 then 0.68 elseif index<3.5 then 0.87 elseif index<4.5 then 1
      elseif index<6.5 then 0.71 else 0.97);
    panes=noEvent(if level>1.5 then 1 elseif style>0.5 and style<1.5 then 3 else 2);
  end Coachwork;

  model Wheels "Rolling hub, tyre silhouette and alloy spoke layout"
    input Real style,level,side,index;
    output Real segments,offset,height,radius,cy,cz,tread,spoke,spokes;
  protected
    RunningGear gear(style=style);
    Real angle,unit;
  equation
    segments=noEvent(if level<0.5 then 24 elseif level<1.5 then 12 else 6);
    offset=side*(gear.halfWidth+0.019);
    height=gear.radius-0.012;
    radius=gear.radius;
    angle=side*index*6.283185307179586/segments;
    cy=cos(angle)*radius;
    cz=sin(angle)*radius;
    tread=side*radius*0.63;
    spokes=noEvent(if style<0.5 then 8 elseif style<1.5 then 6 else 8);
    unit=index*spokes/segments;
    spoke=noEvent(if level<0.5 then (if unit-noEvent(floor(unit))<0.22 then 1 else 0)
      elseif level<1.5 then index-2*noEvent(floor(index/2)) else 1);
  end Wheels;

  model Fender "The body lip stays fixed while the contact patch and spokes rotate"
    input Real style,level,side,index;
    output Real steps,innerX,innerY,innerZ,outerX,outerY,outerZ;
  protected
    RunningGear gear(style=style);
    Real angle,inside,outside;
  equation
    steps=noEvent(if level<0.5 then 14 elseif level<1.5 then 8 else 0);
    angle=side*3.141592653589793*(index/max(1,steps)-0.5);
    inside=gear.radius*1.014;
    outside=gear.radius*noEvent(if style>0.5 and style<2.5 then 1.21 else 1.13);
    innerX=side*(gear.halfWidth+0.03);
    innerY=inside*cos(angle);
    innerZ=inside*sin(angle);
    outerX=side*(gear.halfWidth+0.002);
    outerY=outside*cos(angle);
    outerZ=outside*sin(angle);
  end Fender;

  model Paint "Linear enamel tints for the moving exemplars"
    input Real style;
    output Real red,green,blue;
  equation
    red=noEvent(if style<0.5 then 0.054 elseif style<1.5 then 0.63 else 0.39);
    green=noEvent(if style<0.5 then 0.162 elseif style<1.5 then 0.65 else 0.048);
    blue=noEvent(if style<0.5 then 0.31 elseif style<1.5 then 0.64 else 0.026);
  end Paint;

  model Parts "Mirrored trim and light fittings relative to each vehicle's hard points"
    // Last visible LOD, kind (0 all, 1 crossover, 2 pickup),
    // finish (1 enamel, 2 trim, 3 running lamp, 4 tail lamp), X as a fraction of half-width plus
    // offset, height above belt/roof, longitudinal anchor plus offset,
    // width/height/depth, linear RGB. Negative sizes scale with the envelope.
    parameter Real parts[:,15]=[
      // Air intake, lower splitter, chrome strips, number plate and running lights
      1,0,2,0,0,0,-.31,-1,.012,-.47,.216,.097,.014,.018,.021;
      0,0,2,0,0,0,-.235,-1,-.042,-.445,.016,.013,.44,.46,.47;
      0,0,2,0,0,0,-.322,-1,-.042,-.445,.013,.013,.20,.22,.24;
      0,0,2,0,0,0,-.397,-1,-.042,-.445,.014,.013,.43,.46,.49;
      0,0,2,0,0,0,-.31,-1,-.054,.073,.061,.013,.65,.67,.70;
      0,0,2,0,0,0,-.464,-1,.011,-.68,.052,.088,.047,.052,.060;
      1,0,2,.66,0,0,-.226,-1,.027,.347,.151,.102,.028,.032,.033;
      2,0,3,.66,0,0,-.22,-1,-.032,.312,.076,.018,.87,.93,1;
      0,0,2,.821,0,0,-.238,-1,-.012,.034,.099,.058,1,.36,.012;
      1,2,2,0,0,0,-.455,-1,.009,-.452,.103,.107,.026,.027,.029;
      0,2,2,.285,0,0,-.345,-1,-.058,.038,.232,.023,.42,.45,.47;
      0,2,2,.151,0,0,-.345,-1,-.058,.036,.232,.023,.42,.45,.47;
      0,2,2,0,0,0,-.543,-1,-.006,-.838,.121,.153,.29,.33,.35;
      0,1,2,0,0,0,-.456,-1,-.029,-.445,.086,.067,.031,.034,.039;
      0,1,2,.523,0,0,-.416,-1,-.022,.117,.074,.042,.82,.89,.94;
      0,0,2,.621,0,0,-.401,-1,.019,.182,.048,.074,.026,.031,.036;
      // Rear bumper, plate, taillights, high brake light and chrome exhaust
      1,0,2,0,0,0,-.31,1,-.012,.42,.18,.065,.041,.052,.058;
      1,0,2,0,0,0,-.31,1,.024,.324,.143,.013,.78,.77,.69;
      2,0,4,.676,0,0,-.176,1,-.001,.329,.127,.067,.78,.013,.006;
      0,0,2,.636,0,0,-.199,1,.034,.129,.03,.018,.92,.59,.31;
      0,0,2,.6,0,0,-.554,1,-.034,.112,.062,.096,.088,.083,.079;
      // Wing mirrors with a dark base and bright rearward glass
      1,0,2,1,-.016,0,.055,-2,.263,.236,.072,.086,.018,.024,.032;
      0,0,1,1,.071,0,.099,-2,.256,.19,.095,.14,.77,.78,.79;
      0,0,2,1,.077,0,.099,-2,.33,.17,.078,.013,.38,.47,.53;
      // Rockers, shut lines, chrome handles and belt moulding
      0,0,2,1,-.008,0,-.484,0,0,.031,.067,1.98,.055,.063,.07;
      0,0,2,1,-.003,0,-.21,0,-.085,.025,.033,.155,.39,.42,.45;
      0,0,2,1,-.003,0,-.21,0,.764,.025,.033,.155,.39,.42,.45;
      0,0,2,1,-.003,0,-.302,0,.085,.016,.368,.01,.055,.059,.065;
      0,0,2,1,-.055,0,-.015,0,0,.025,.024,1.74,.55,.58,.62;
      // Sport utility roof rails
      0,1,2,.641,0,1,.048,0,.245,.05,.044,1.842,.105,.111,.117;
      0,1,2,.641,0,1,.019,0,-.557,.042,.071,.083,.053,.058,.063;
      0,1,2,.641,0,1,.019,0,1.024,.042,.071,.083,.053,.058,.063;
      // Pickup cargo liner, rails, tailgate and side step
      2,2,2,0,0,0,.026,3,0,-.879,.076,-.895,.036,.041,.044;
      1,2,1,.893,0,0,.107,3,0,.11,.245,-.918,.92,.92,.92;
      1,2,1,0,0,0,.105,1,-.106,-.866,.238,.104,.93,.94,.95;
      0,2,2,0,0,0,.133,1,-.048,.254,.061,.022,.032,.037,.043;
      0,2,2,.893,0,0,.236,3,0,.119,.024,-.922,.045,.044,.041;
      0,2,2,0,0,0,.233,1,-.106,-.852,.026,.115,.052,.054,.051;
      0,2,2,.18,0,0,.068,3,0,.045,.015,-.88,.068,.071,.073;
      0,2,2,.49,0,0,.068,3,0,.045,.015,-.88,.068,.071,.073;
      0,2,2,1,.024,0,-.765,0,-.192,.154,.071,2.02,.062,.071,.086];
    output Real count;
  equation
    count=size(parts,1);
  end Parts;

  model Fitting "Resolve a trim row in the local body frame"
    input Real style,level,side,limit,kind,surface,across,bias,high,rise,anchor,offset,w,h,d;
    output Real finish,x,y,z,width,height,depth;
  protected
    RunningGear gear(style=style);
    Coachwork lower(style=style,level=level,index=5);
    Coachwork upper(style=style,level=level,index=7);
    Real half,run;
  equation
    half=gear.halfLength;
    run=half-lower.tail;
    finish=noEvent(if level>limit or (side<0 and abs(across)+abs(bias)<0.001) or
      (kind>0.5 and abs(kind-style)>0.1) then 0 else surface);
    x=side*(across*gear.halfWidth+bias);
    y=noEvent(if high>0 then upper.y else lower.y-0.012)+rise;
    z=offset+noEvent(if anchor< -1.5 then lower.nose elseif anchor< -0.5 then -half
      elseif anchor<0.5 then 0 elseif anchor<1.5 then half else lower.tail+run/2);
    width=noEvent(if w<0 then -2*w*gear.halfWidth else w);
    height=h;
    depth=noEvent(if d<0 then -d*run else d);
  end Fitting;
  annotation(Documentation(info="<html>
<p><code>RunningGear</code> maps a style code to axle positions and body half dimensions in
metres. Style 0 selects a sedan with half width 0.91 m, giving a full width of 1.82 m.</p>
</html>"));
end VehicleFleet;
