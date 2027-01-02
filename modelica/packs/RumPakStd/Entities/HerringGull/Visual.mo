// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.HerringGull;
package Visual "Herring gull in the catalog's forward, up, starboard frame"
  constant Real halfFan=.51 "Angle of an outer toe at full web extension [rad]";

  model Rig "Nested sweep, incidence and elevation about the flight model's pivots"
    parameter String bones[27]={"PortSweep","PortIncidence","PortArm","PortHandSweep","PortHand",
      "StarboardSweep","StarboardIncidence","StarboardArm","StarboardHandSweep","StarboardHand",
      "TailPitch","TailCant","PortFan","StarboardFan","PortHip","PortAnkle","StarboardHip","StarboardAnkle",
      "PortToes","PortOuter","PortInner","StarboardToes","StarboardInner","StarboardOuter",
      "Neck","Nape","Head"};
    parameter String signals[27]={"system.shoulderSweep","system.incidence","system.portShoulder","system.wristSweep","system.portWrist",
      "system.shoulderSweep","system.incidence","system.starboardShoulder","system.wristSweep","system.starboardWrist",
      "system.tailPitch","system.tailCant","system.tailSpread","system.tailSpread",
      "system.portHip","system.portAnkle","system.starboardHip","system.starboardAnkle",
      "system.toeTuck","system.portFold","system.portFold","system.toeTuck","system.starboardFold","system.starboardFold",
      "system.neckLift","system.headPitch","system.headRoll"};
    parameter Integer parents[27]={0,1,2,3,4,0,6,7,8,9,0,11,12,12,0,15,0,17,16,19,19,18,22,22,0,25,26};
    parameter Real centers[27,3]={
      {.009,.029,-.038},{.009,.029,-.038},{.009,.029,-.038},{.009,.062,-.341},{.009,.062,-.341},
      {.009,.029,.038},{.009,.029,.038},{.009,.029,.038},{.009,.062,.341},{.009,.062,.341},
      {-.158,.024,0},{-.158,.024,0},{-.158,.024,0},{-.158,.024,0},
      {-.096,-.05,-.042},{-.173,-.123,-.042},{-.096,-.05,.042},{-.173,-.123,.042},
      {-.173,-.123,-.042},{-.173,-.123,-.042},{-.173,-.123,-.042},
      {-.173,-.123,.042},{-.173,-.123,.042},{-.173,-.123,.042},
      {.096,.002,0},{.208,.001,0},{.208,.001,0}};
    parameter Real axes[27,3]={
      {0,1,0},{0,0,1},{1,0,0},{0,1,0},{1,0,0},
      {0,-1,0},{0,0,-1},{-1,0,0},{0,-1,0},{-1,0,0},
      {0,0,1},{1,0,0},{0,-1,0},{0,1,0},
      {0,0,-1},{0,0,-1},{0,0,-1},{0,0,-1},
      {0,0,-1},{0,-1,0},{0,1,0},{0,0,-1},{0,-1,0},{0,1,0},
      {0,0,1},{0,0,1},{1,0,0}};
  end Rig;

  model Skin "Soft transitions at the wrist, fan and webbed feet"
    input Real x,y,z,wing,tail,leg;
    output Real parent,child,fin,baseWeight,jointWeight,finWeight;
  protected
    Real side,t,offset,shank,rootWeight,neck,skull;
  equation
    side=noEvent(if z<0 then 0 else 1);
    offset=z-(2*side-1)*.042;
    shank=(-.077*(x+.096)-.073*(y+.050))/(.077^2+.073^2);
    rootWeight=noEvent(if leg>.5 and leg<1.5 then min(1,max(0,(.21-shank)/.38)) else 0);
    neck=min(1,max(0,(x-.048)/.10));
    skull=min(1,max(0,(x-.153)/.074));
    parent=noEvent(if leg>1 then 19+3*side elseif wing>0 then 3+5*side elseif tail>0 then 12 elseif leg>0 then 15+2*side else 25);
    child=noEvent(if leg>1 then parent+(if offset<0 then 1 else 2) elseif wing>0 then parent+2 elseif tail+leg>0 then parent+1+tail*side else 27);
    t=noEvent(if leg>1 then abs(offset)/max(.004,(x+.173)*tan(halfFan)) elseif wing>0 then (abs(z)-.277)/.128 elseif tail>0 then abs(z)/.080
      elseif leg>0 then (shank-.78)/.20 else skull^2*(3-2*skull));
    jointWeight=max(0,min(1,t));
    fin=0;
    finWeight=noEvent(if wing+leg+tail>0 then rootWeight else 1-neck^2*(3-2*neck));
    baseWeight=1-jointWeight-finWeight;
  end Skin;

  model Plumage "Meridians of the white breast, neck and crown, and the ten outer primaries"
    parameter Real body[21,4]={
      {-.247,.032,.003,.004},{-.21,.025,.037,.028},{-.158,.014,.059,.047},
      {-.095,.005,.074,.064},{-.032,.000,.084,.072},{.036,.000,.083,.074},
      {.085,.001,.076,.066},{.118,.001,.067,.058},{.150,.001,.056,.050},
      {.173,.001,.049,.044},{.196,.002,.045,.040},{.211,.002,.043,.038},
      {.226,.002,.041,.037},{.237,.001,.039,.035},{.246,0,.036,.033},
      {.255,-.0015,.032,.030},{.263,-.003,.027,.026},{.271,-.005,.021,.020},
      {.279,-.008,.014,.013},{.283,-.010,.009,.008},{.285,-.011,.002,.002}} "Forward, centre height, half-breadth and half-depth";
    parameter Real primary[10,2]={{-.161,.471},{-.173,.504},{-.184,.536},{-.191,.565},
      {-.189,.596},{-.180,.623},{-.168,.651},{-.154,.672},{-.142,.689},{-.128,.704}};
    parameter Real stations[29]={.038,.056,.075,.095,.115,.135,.155,.175,.195,.215,.235,.255,.275,
      .295,.315,.335,.355,.375,.395,.415,.435,.455,.475,.495,.515,.535,.555,.575,.590};
    parameter Integer feathers[3]={16,10,20} "Secondaries, primaries, coverts";
    parameter Real shaft[15]={0,.12,.27,.43,.57,.67,.74,.80,.85,.893,.93,.96,.98,.994,1};
    parameter Real vane[7]={-1,-.6,-.09,0,.09,.6,1};
  end Plumage;

  model Contour "Cubic loft through the torso sections"
    input Real x0,h0,w0,r0,x1,h1,w1,r1,x2,h2,w2,r2,x3,h3,w3,r3,row,rows,column,columns;
    output Real x,y,z,u,v,red,green,blue;
  protected
    Real t,a,b,c,d,angle,height,radius,width,mantle,orbit,brow,cheek,lore,shade;
  equation
    t=row/rows;
    a=-.5*t*(1-t)^2;
    b=1+t*t*(1.5*t-2.5);
    c=.5*t*(1+t*(4-3*t));
    d=-.5*t*t*(1-t);
    angle=6.283185307179586*column/columns;
    x=a*x0+b*x1+c*x2+d*x3;
    height=a*h0+b*h1+c*h2+d*h3;
    radius=a*r0+b*r1+c*r2+d*r3;
    width=a*w0+b*w1+c*w2+d*w3;
    y=height+radius*sin(angle);
    orbit=exp(-((x-.237)/.010)^2-((y-.007)/.0075)^2);
    brow=exp(-((x-.237)/.018)^2-((y-.015+.21*(x-.237))/.0045)^2);
    cheek=exp(-((x-.224)/.026)^2-((y+.009)/.014)^2);
    lore=exp(-((x-.248)/.029)^2-((y+.010+.18*(x-.248))/.0038)^2);
    z=-(width-.0015*orbit+.0012*brow+.0014*cheek-.0007*lore)*cos(angle);
    u=10*x;
    v=10*(y+.45*abs(z));
    mantle=max(0,min(1,(.123-x)/.074))*max(0,min(1,(sin(angle)-.21)/.65));
    shade=.50*orbit+.16*lore+.095*cheek;
    red=.96-.64*mantle-shade;
    green=.96-.59*mantle-shade;
    blue=.933-.50*mantle-.92*shade;
  end Contour;

  model Vane "Tapered primaries, secondaries and overlapping coverts on the feather atlas"
    input Real kind,index,t,crossing,tipX,tipSpan,face;
    output Real chord,span,relief,u,v;
  protected
    Real primary,covert,root,baseX,dx,ds,breadth,width,off,length_m,atlas,tileRow;
  equation
    primary=noEvent(if kind>.5 and kind<1.5 then 1 else 0);
    covert=noEvent(if kind>1.5 then 1 else 0);
    root=noEvent(if primary>0 then .37+.0135*index elseif covert>0 then .06+.023*index else .05+.024*index);
    baseX=.044+.025*covert-.11*max(0,(root-.32)/.24)^2;
    dx=noEvent(if primary>0 then tipX-baseX else -.215+.059*covert+.039*max(0,(root-.24)/.30));
    ds=noEvent(if primary>0 then tipSpan-root else .021+.013*covert+.029*max(0,(root-.29)/.19));
    length_m=sqrt(dx^2+ds^2);
    width=.019+.005*primary-.0015*covert;
    breadth=sqrt(max(.0001,1-max(0,(t-.86)/.14)^2))*(.51+.49*sin(1.57079632679*t));
    off=crossing*width*breadth*noEvent(if crossing>0 then .78 else 1);
    chord=baseX+dx*t+ds*off/length_m;
    span=root+ds*t-dx*off/length_m;
    relief=.0007+.0016*covert+.00052*(1-abs(crossing))+.00042*exp(-245*crossing^2)+.00055*sin(3.14159265359*t);
    atlas=noEvent(if primary>0 then index+2 else 1-covert);
    tileRow=noEvent(floor(atlas/6));
    u=(atlas-6*tileRow+(4.5+103.5*(1+crossing))/216)/6;
    v=(tileRow+1-face+(4.5+207*t)/216)/4;
  end Vane;

  model Wing "Continuous camber and thickness through the elbow and black wingtips"
    input Real side,face,span,chord,relief,row,rows;
    output Real x,y,z,u,v,red,green,blue;
  protected
    Real s,outerSpan,lead,trail,f,center,thickness,t;
  equation
    s=min(.59,span);
    outerSpan=max(0,(s-.32)/.27);
    lead=.079+.042*sin(5.7*s)-.118*outerSpan^2;
    trail=-.125-.022*sin(7*s)+.043*outerSpan;
    f=.5-.5*cos(3.141592653589793*row/rows);
    x=noEvent(if relief>0 then chord else lead+(trail-lead)*f);
    z=side*span;
    t=max(0,min(1,(x-lead)/(trail-lead)));
    center=.020+.044*sin(5.11*s)-.19*max(0,span-.59);
    thickness=.0185-.015*(s/.59)^1.65;
    y=center+.007*sin(3.14159265359*t)+face*(2*thickness*sqrt(max(0,t*(1-t)))*(1.22-.50*t)+relief);
    u=span*8;
    v=t*2;
    red=noEvent(if relief>0 then 1 else .548-.249*face);
    green=noEvent(if relief>0 then 1 else .584-.240*face);
    blue=noEvent(if relief>0 then 1 else .611-.185*face);
  end Wing;

  model Bill "Tapering culmen and hooked nail above the red gonys"
    input Real row,rows,column,columns,face;
    output Real x,y,z,u,v,red,green,blue;
  protected
    Real t,angle,tip,seam,depth,across,spot,nostril,edge,throat,nail;
  equation
    t=row/rows;
    angle=3.141592653589793*column/columns;
    across=cos(angle);
    tip=sqrt(max(.00001,1-max(0,(t-.785)/.215)^2));
    nail=max(0,(t-.836)/.164);
    throat=max(0,1-4*t);
    x=.255+.088*t-.012*throat^2*across^6;
    seam=-.011-.021*t-.0025*t^2-.006*nail^2+.0015*throat;
    depth=noEvent(if face>0 then .020-.010*t+.0016*exp(-90*(t-.79)^2)
      else (.0098-.0046*t+.0039*exp(-65*(t-.754)^2))*(1-nail)^2);
    y=seam+face*depth*tip*sin(angle);
    z=-(.0168-.009*t+.015*throat^2*across^4)*tip*across;
    spot=noEvent(if face<0 then min(1,2*exp(-139*(t-.75)^2-12*(abs(across)-.69)^2)) else 0);
    nostril=noEvent(if face>0 then min(1,1.7*exp(-426*(t-.433)^2-660*(abs(across)-.885)^2)) else 0);
    edge=max(0,1-10*sin(angle))*(1-nail);
    red=(.99-.17*spot)*(1-.94*nostril)*(1-.75*edge);
    green=(.51+.049*face-.433*spot+.118*throat)*(1-.96*nostril)*(1-.82*edge);
    blue=(.078-.056*spot+.14*nail)*(1-.88*nostril)*(1-.71*edge);
    u=t;
    v=across;
  end Bill;

  model Eye "Pale iris behind an oblique, partly hooded lid"
    input Real side,row,rows,column,columns;
    output Real x,y,z,u,v,red,green,blue;
  protected
    Real r,a,dx,dy,dome,iris,pupil,ring,lid,spark,fibre,upper;
  equation
    r=max(.002,row/rows);
    a=6.283185307179586*column/columns;
    dx=.0084*r*cos(a);
    dy=.0069*r*sin(a)-.19*dx-.0007*r^2*sin(a)^2;
    x=.237+dx;
    y=.007+dy;
    dome=.0024*max(0,1-(r/.77)^2);
    z=side*(.03895-.26*dx-.205*dy-9*dx^2-12*dy^2+dome-.0039*r^5);
    iris=max(0,min(1,15*(.578-r)));
    pupil=max(0,min(1,27*(.298-r)));
    ring=max(0,min(1,19*(r-.603)));
    lid=max(0,min(1,10*(r-.684+.073*sin(a))));
    upper=1-.48*max(0,sin(a))*min(1,2*r);
    spark=exp(-235*((r*cos(a)-.166)^2+(r*sin(a)-.167)^2));
    fibre=(.83+.10*cos(21*a+4*r)+.06*cos(35*a-3*r))*upper;
    red=min(1,.018+.94*spark+.79*fibre*(iris-pupil)+.33*upper*ring+.46*lid);
    green=min(1,.014+.96*spark+.69*fibre*(iris-pupil)+.154*upper*ring+.58*lid);
    blue=min(1,.012+.99*spark+.37*fibre*(iris-pupil)+.061*upper*ring+.645*lid);
    u=dx;
    v=dy;
  end Eye;

  model Leg "Tapered scaly tarsus, thicker at the joints"
    input Real side,row,rows,column,columns;
    output Real x,y,z,u,v,red,green,blue;
  protected
    Real t,angle,radius,ridge,taper,plume;
  equation
    t=-.24+1.295*row/rows;
    angle=6.283185307179586*column/columns;
    ridge=.5+.5*cos(155*t);
    taper=sqrt(max(.0001,1-max(0,(t-1)/.055)^2));
    plume=max(0,min(1,7*(.37+.026*sin(6*angle)-t)));
    radius=(.0046+.008*exp(-18*t^2)+.0026*exp(-134*(t-.978)^2)+.00021*ridge)*taper;
    x=-.096-.077*t+.688*radius*cos(angle);
    y=-.050-.073*t-.726*radius*cos(angle);
    z=side*.042+.87*radius*sin(angle);
    red=.74+.074*ridge+.123*plume;
    green=.31+.067*ridge+.55*plume;
    blue=.245+.061*ridge+.595*plume;
    u=t;
    v=column/columns;
  end Leg;

  model Digit "Three knuckled toes, a short raised hallux and downcurved claws"
    input Real side,toe,row,rows,column,columns;
    output Real x,y,z,u,v,red,green,blue;
  protected
    Real t,a,fan,reach,along,radius,bend,scale,claw,pad,knee;
  equation
    t=row/rows;
    a=6.283185307179586*column/columns;
    fan=noEvent(if toe< -1 then 3.14159265359 else toe*halfFan);
    reach=noEvent(if toe< -1 then .017 elseif abs(toe)<.5 then .078 else .071);
    along=t*reach;
    bend=max(0,(t-.897)/.103);
    pad=exp(-275*(t-.847)^2)+.78*exp(-209*(t-.52)^2)+.75*exp(-232*(t-.26)^2);
    scale=noEvent(if toe< -1 then .68 elseif abs(toe)<.5 then 1 else .889);
    knee=noEvent(if toe< -1 then .004*t else -.009*(1-exp(-6*t))+.0016*pad);
    radius=scale*(.0044-.0025*t+.00079*pad+.00017*sin(86*t))*(1-.96*bend);
    x=-.173+along*cos(fan)-radius*sin(fan)*sin(a);
    y=-.123+knee+radius*cos(a)-.0035*bend^2;
    z=side*.042+along*sin(fan)+radius*cos(fan)*sin(a);
    claw=max(0,min(1,41*(t-.889)));
    red=(.80+.063*pad)*(1-.91*claw);
    green=(.34+.071*pad)*(1-.85*claw);
    blue=(.26+.072*pad)*(1-.81*claw);
    u=t;
    v=column/columns;
  end Digit;

  model Web "Two scalloped membranes between the three front toes"
    input Real side,toe,face,row,rows,column,columns;
    output Real x,y,z,u,v,red,green,blue;
  protected
    Real t,s,bow,vein,reach,arch;
  equation
    t=.043+.957*row/rows;
    s=column/columns;
    bow=4*s*(1-s);
    vein=sin(29*s+2*t)^8;
    reach=t*(1-.17*bow);
    arch=.0022*bow*sin(3.14159265359*reach);
    x=-.173+reach*(.0665*(1-s)+.0605*s*cos(halfFan));
    y=-.123-.009*(1-exp(-5.1*reach))-arch+face*(.00048+.00012*vein);
    z=side*.042+toe*reach*s*.0605*sin(halfFan);
    red=.82-.08*vein-.055*t;
    green=.388-.082*vein+.07*bow;
    blue=.283-.046*vein+.071*bow;
    u=t;
    v=s;
  end Web;

  model SurfaceNormal "Normal of a loft at a mesh vertex, with the outward winding"
    input Real ax,ay,az,bx,by,bz,cx,cy,cz,dx,dy,dz,orientation;
    output Real nx,ny,nz;
  protected
    Real x,y,z,scale;
  equation
    x=(by-ay)*(dz-cz)-(bz-az)*(dy-cy);
    y=(bz-az)*(dx-cx)-(bx-ax)*(dz-cz);
    z=(bx-ax)*(dy-cy)-(by-ay)*(dx-cx);
    scale=orientation/max(1e-18,sqrt(x*x+y*y+z*z));
    nx=x*scale;
    ny=y*scale;
    nz=z*scale;
  end SurfaceNormal;
  annotation(Documentation(info="<html>
<p>Use <code>Rig</code> to inspect the order of wing rotations and <code>Skin</code> to follow
deformation near the wrist. The mesh uses forward, up and starboard axes, so its vertical
coordinate is the second component.</p>
</html>"));
end Visual;
