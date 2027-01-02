// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Ocean.Harbor;
package KeeperHouse "Lighthouse and keeper's house survey. Local +y runs in from the threshold."
  constant Real upper=2.74,loft=5.49,landing=10.41,wall=.22,ridge=7.55,pitch=.7;
  constant Real stairX=2.5,halfRun=.61,first=1,last=4.52,lip=.025,board=.038;
  constant Real loftHalf=.51,loftStart=-4.18,loftEnd=-.33,treads=16;
  constant Real steps=60,perTurn=20,angle0=.43,rail=1.36,tau=6.283185307179586;
  constant Real dormerHalf=.93,dormerBack=1.55,stackWidth=.76,stackDepth=.62,stackTop=8.88;
  constant Real towerWidth=2.32,wallCount=12,facets=16;

  model Layout
    output Real upstairs,attic,eave,gallery,wallThickness,roofRidge,roofPitch,walls,faces;
  equation
    upstairs=upper;
    attic=loft;
    eave=5.6;
    gallery=landing;
    wallThickness=wall;
    roofRidge=ridge;
    roofPitch=pitch;
    walls=wallCount;
    faces=facets;
  end Layout;

  model Stairs
    output Real x,half,start,finish,count,nosing,tread;
  equation
    x=stairX;
    half=halfRun;
    start=first;
    finish=last;
    count=treads;
    nosing=lip;
    tread=board;
  end Stairs;

  model Attic
    output Real half,start,finish,count;
  equation
    half=loftHalf;
    start=loftStart;
    finish=loftEnd;
    count=treads;
  end Attic;

  model Spiral
    output Real count,turn,start,radius;
  equation
    count=steps;
    turn=perTurn;
    start=angle0;
    radius=rail;
  end Spiral;

  model Dormer
    output Real halfWidth,back;
  equation
    halfWidth=dormerHalf;
    back=dormerBack;
  end Dormer;

  model Chimney
    output Real width,depth,shoulder,crown,top;
  equation
    width=stackWidth;
    depth=stackDepth;
    shoulder=8.08;
    crown=8.34;
    top=stackTop;
  end Chimney;

  model Hearth
    input Real depth,index;
    output Real x,y,angle;
  equation
    x=noEvent(if index<.5 then -2.43 else 4.47);
    y=noEvent(if index<.5 then .53 else depth/2);
    angle=noEvent(if index<.5 then 0 else tau/4);
  end Hearth;

  model Slab "Four floor panels around either stairwell or five roof panels around the dormer"
    input Real depth,level,index;
    output Real west,east,south,north;
  protected
    Real a,b,c,d;
  equation
    a=noEvent(if level<.5 then stairX-halfRun elseif level<1.5 then loftStart else -dormerHalf);
    b=noEvent(if level<.5 then stairX+halfRun elseif level<1.5 then loftEnd else dormerHalf);
    c=noEvent(if level<.5 then first else depth/2-loftHalf);
    d=noEvent(if level<.5 then last else depth/2+loftHalf);
    west=noEvent(if level<1.5 then (if index<.5 then -5 elseif index<1.5 then b else a)
      elseif index<.5 or index>3.5 then -5.39 elseif index<2.5 then a else b);
    east=noEvent(if level<1.5 then (if index<.5 then a elseif index<1.5 then 5 else b)
      elseif index<.5 then a elseif index<2.5 then b else 5.39);
    south=noEvent(if level<1.5 then (if index<2.5 then 0 else d)
      elseif index>3.5 then depth/2 elseif index>1.5 and index<2.5 then dormerBack else -.39);
    north=noEvent(if level<1.5 then (if index>1.5 and index<2.5 then c else depth)
      elseif index>3.5 then depth+.39 elseif index>.5 and index<1.5 then 0 else depth/2);
  end Slab;

  model Tower "Closest turn to the current foot, valid ascending or descending"
    input Real dx,dy,h;
    output Real r,z,gx,gy,spiral;
  protected
    Real lap,raw,angle,t,denom;
  equation
    r=sqrt(dx^2+dy^2);
    lap=landing*perTurn/steps;
    raw=(atan2(dy,noEvent(if r<1e-12 then 1 else dx))-angle0)/tau+1;
    angle=raw-noEvent(floor(raw));
    t=noEvent(floor(h/lap-angle+.5))+angle;
    spiral=noEvent(if r>.17 and r<rail+.03 and t>=0 and t<=steps/perTurn
      and abs(h-t*lap)<lap/2 then 1 else 0);
    z=noEvent(if spiral>.5 then t*lap elseif h>landing-1.4 then landing else 0);
    denom=max(1e-12,tau*r*r);
    gx=-dy*lap/denom;
    gy=dx*lap/denom;
  end Tower;

  model Floor "Select the uppermost accessible walking surface at a supplied foot height"
    input Real east,north,foot,tx,ty,radius,west,right,back,rear,deck;
    output Real valid,height,gx,gy,setX,setY;
  protected
    Tower tower(dx=east-tx,dy=north-ty,h=foot-deck);
    Real x,y,h,loftSlope,rate,onLoft,onStair,onTower,bridge,above,house;
  equation
    h=foot-deck;
    x=east-(west+right)/2;
    y=north-back;
    onTower=noEvent(if tower.r<=radius then 1 else 0);
    bridge=noEvent(if east>tx and east<west and abs(north-ty)<.95 then 1 else 0);
    valid=noEvent(if onTower>.5 or bridge>.5 or (east>=west and east<=right and north>=back and north<=rear)
      then 1 else 0);
    loftSlope=(loft-upper)/(loftEnd-loftStart);
    rate=upper/(last-first);
    house=noEvent(if onTower<.5 and bridge<.5 and valid>.5 then 1 else 0);
    onLoft=noEvent(if house>.5 and h>upper-.25 and abs(y-(rear-back)/2)<loftHalf
      and x>=loftStart and x<=loftEnd then 1 else 0);
    above=noEvent(if h>(loft+upper)/2 then 1 else 0);
    onStair=noEvent(if house>.5 and onLoft<.5 and above<.5 and abs(x-stairX)<halfRun
      and y>=first and y<last then 1 else 0);
    height=noEvent(if onTower>.5 then deck+tower.z elseif bridge>.5 then deck
      elseif onLoft>.5 then deck+upper+(x-loftStart)*loftSlope elseif above>.5 then deck+loft
      elseif onStair>.5 then deck+(y-first)*rate elseif h>upper/2 then deck+upper else deck);
    setX=max(onLoft,onTower*tower.spiral);
    setY=max(onStair,onTower*tower.spiral);
    gx=noEvent(if onLoft>.5 then loftSlope else tower.gx);
    gy=noEvent(if onStair>.5 then rate else tower.gy);
  end Floor;

  model Wall "Perimeter, door lintels, covered passage and stairwell cheeks in diagram order"
    input Real west,east,back,north,deck,tx,ty,index;
    output Real x,y,z,hx,hy,hz,yaw;
  protected
    Real cx,left,right,south,rear,lo,hi,side;
  equation
    cx=(west+east)/2;
    side=noEvent(if index<8.5 or (index>9.5 and index<10.5) then -1 else 1);
    left=noEvent(if index<.5 then west elseif index<1.5 then cx+.65
      elseif index<2.5 then cx-.65 elseif index<3.5 then west elseif index<4.5 then east-wall
      elseif index<7.5 then west elseif index<9.5 then tx+2
      elseif index<10.5 then cx+stairX-halfRun-.045 else cx+stairX+halfRun-.03);
    right=noEvent(if index<.5 then cx-.65 elseif index<1.5 then east
      elseif index<2.5 then cx+.65 elseif index<4.5 then east
      elseif index<7.5 then west+wall elseif index<9.5 then west
      elseif index<10.5 then cx+stairX-halfRun+.03 else cx+stairX+halfRun+.045);
    south=noEvent(if index<2.5 then back elseif index<3.5 then north-wall
      elseif index<5.5 then back elseif index<6.5 then ty+.76 elseif index<7.5 then ty-.76
      elseif index<9.5 then ty+side*.88-.115 else back+first);
    rear=noEvent(if index<2.5 then back+wall elseif index<4.5 then north
      elseif index<5.5 then ty-.76 elseif index<6.5 then north elseif index<7.5 then ty+.76
      elseif index<9.5 then ty+side*.88+.115 else back+last);
    lo=noEvent(if index>1.5 and index<2.5 then 2.3 elseif index>6.5 and index<7.5 then 2.37 else 0);
    hi=noEvent(if index<7.5 then 5.4 elseif index<9.5 then 2.55 else upper+.91);
    x=(left+right)/2;
    y=(south+rear)/2;
    z=deck+(lo+hi)/2;
    hx=(right-left)/2;
    hy=(rear-south)/2;
    hz=(hi-lo)/2;
    yaw=0;
  end Wall;

  model Column "Faceted tower with east doorway and central newel"
    input Real tx,ty,deck,index;
    output Real x,y,z,hx,hy,hz,yaw;
  protected
    Real bottom,top,r;
  equation
    bottom=noEvent(if index<.5 then 2.4 else 0);
    top=noEvent(if index<facets then landing else landing+1.2);
    yaw=noEvent(if index<facets then index*tau/facets else 0);
    r=noEvent(if index<facets then towerWidth else 0);
    x=tx+r*cos(yaw);
    y=ty+r*sin(yaw);
    z=deck+(top+bottom)/2;
    hx=noEvent(if index<facets then .13 else .135);
    hy=noEvent(if index<facets then .47 else .135);
    hz=(top-bottom)/2;
  end Column;

  model Fixture "Local fireplace, flue, porch column or rail"
    input Real west,east,back,deck,kind,u,v,angle;
    output Real x,y,z,hx,hy,hz,yaw;
  protected
    Real cx;
  equation
    cx=(west+east)/2;
    x=noEvent(if kind<2.5 then cx+u else cx+u*3.02);
    y=noEvent(if kind<1.5 then back+v else back-1.52);
    hz=noEvent(if kind<.5 then .58 elseif kind<1.5 then (stackTop-1.16)/2
      elseif kind<2.5 then 1.34 else .48);
    z=deck+noEvent(if kind>.5 and kind<1.5 then (stackTop+1.16)/2 else hz);
    hx=noEvent(if kind<.5 then .66 elseif kind<1.5 then stackWidth/2 elseif kind<2.5 then .085 else 1.9);
    hy=noEvent(if kind<.5 then .32 elseif kind<1.5 then stackDepth/2 elseif kind<2.5 then .085 else .055);
    yaw=angle;
  end Fixture;

  model Interior "Clip each plank surface to the plaster wall faces"
    input Real a,b,c,d,depth;
    output Real west,east,south,north;
  equation
    west=max(a,-(5-wall));
    east=min(b,5-wall);
    south=max(c,wall);
    north=min(d,depth-wall);
  end Interior;

  model Tread "Main, loft and helical steps share the support surface's rise and run"
    input Real index;
    output Real step,rise,y,z,span,tilt;
    output Real run,atticX,atticZ,atticSpan,atticTilt,angle,turn,h,x0,y0,x1,y1,dz;
  equation
    step=(last-first)/treads;
    rise=upper/treads;
    y=first+index*step;
    z=(index+1)*upper/treads;
    span=sqrt((last-first)^2+upper^2);
    tilt=atan2(upper,last-first);
    run=(loftEnd-loftStart)/treads;
    atticX=loftStart+index*run;
    atticZ=upper+(loft-upper)*(index+1)/treads;
    atticSpan=sqrt((loftEnd-loftStart)^2+(loft-upper)^2);
    atticTilt=-atan2(loft-upper,loftEnd-loftStart);
    turn=tau/perTurn;
    angle=angle0+index*turn;
    h=landing*(index+1)/steps;
    dz=landing/steps;
    x0=rail*cos(angle);
    y0=rail*sin(angle);
    x1=rail*cos(angle+turn);
    y1=rail*sin(angle+turn);
  end Tread;

  model Runner "Cross section of the runner folding over one stair nose"
    input Real index;
    output Real y0,y1,y2,y3,z0,z1,z2;
  protected
    Tread step(index=index);
    Real pile;
  equation
    pile=.006;
    y0=step.y-lip-pile;
    y1=step.y-lip-pile*sqrt(.5);
    y2=step.y-lip;
    y3=noEvent(if index+1>=treads then last else y2+step.step-pile);
    z0=step.z;
    z1=z0+pile*sqrt(.5);
    z2=z0+pile;
  end Runner;

  model Cloth "Continuous weave along each segment of the stair profile"
    input Real y0,z0,y1,z1,distance;
    output Real left,right,start,finish,next;
  equation
    left=stairX-.41;
    right=stairX+.41;
    next=distance+sqrt((y1-y0)^2+(z1-z0)^2);
    start=distance/.54;
    finish=next/.54;
  end Cloth;
  annotation(Documentation(info="<html>
<p>The local positive y axis points inward from the threshold. Use
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.KeeperHouse.Stairs\">Stairs</a> for
the straight flight and
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.KeeperHouse.Spiral\">Spiral</a> for
the tower. The tower's 60 steps at 20 steps per turn span three turns.</p>
<p>For the collision surfaces of the floors and roof, see
<a href=\"modelica://RumPakStd.Worlds.Ocean.Harbor.KeeperStructure\">KeeperStructure</a>.</p>
</html>"));
end KeeperHouse;
