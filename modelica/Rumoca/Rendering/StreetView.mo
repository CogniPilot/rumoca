// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package StreetView "Deterministic street activity at the current simulation time"
  constant Real pi=atan2(0,-1);

  model Admission "Ignore stale snapshots and discard interpolation history across restarts"
    input Real priorGeneration,priorTick,priorSeconds,generation,tick,seconds;
    output Real accept,snap;
  equation
    snap=noEvent(if generation>priorGeneration then 1 else 0);
    accept=noEvent(if generation>priorGeneration or
      (generation>=priorGeneration and tick>priorTick and seconds>=priorSeconds) then 1 else 0);
  end Admission;

  model Clock "Present only the interval between two committed street snapshots"
    input Real firstSeconds,lastSeconds,firstSun,lastSun,elapsed;
    output Real seconds,sunUp,period;
  protected
    Real fraction;
  equation
    period=0.05;
    fraction=min(1,max(0,elapsed/period));
    seconds=noEvent(if fraction>=1 then lastSeconds else firstSeconds+fraction*(lastSeconds-firstSeconds));
    sunUp=noEvent(if fraction>=1 then lastSun else firstSun+fraction*(lastSun-firstSun));
  end Clock;

  model Progress "Station on a closed path and a stable occupancy draw across sunrise and sunset"
    input Real seconds,speed,offset,length,sunUp,night,day,threshold;
    output Real station,active,travel;
  protected
    Real daylight;
  equation
    daylight=min(1,max(0,(sunUp+.08)/.2));
    active=noEvent(if threshold<night+daylight*(day-night) and length>0 then 1 else 0);
    travel=seconds*speed+offset;
    station=travel-max(.001,length)*noEvent(floor(travel/max(.001,length)));
  end Progress;

  function swing "Phase of the ten-link walking figure advances with distance"
    input Real distance,speed;
    output Real stride;
  algorithm
    stride:=.52*min(1,speed)*sin(2*pi*distance/1.45);
  end swing;

  model Trajectory "Cubic Hermite interpolation with shared route tangents at both ends"
    input Real previous,first,last,following,before,span,after,t;
    output Real position;
    output Real tangent;
  protected
    Real d,m0,m1,a,b;
  equation
    d=last-first;
    m0=noEvent(if before<.001 then d else (last-previous)*span/max(.001,before+span));
    m1=noEvent(if after<.001 then d else (following-first)*span/max(.001,span+after));
    a=m0+m1-2*d;
    b=3*d-2*m0-m1;
    position=first+t*(m0+t*(b+t*a));
    tangent=m0+t*(2*b+3*t*a);
  end Trajectory;

  model Pose "Place the route subject in the east/up/south scene frame"
    input Real station,travel,speed,walk,eyeX,eyeY,eyeZ;
    input Real e0,n0,u0,s0,e1,n1,u1,s1,travel0,travel1;
    input Real prevE,prevN,prevU,prevS,nextE,nextN,nextU,nextS,length,seed;
    output Real x,y,z,qx,qy,qz,qw,phase,walking,visible,odometer;
    output Real width,height,depth;
  protected
    Real fraction,de,dn,du,run,halfYaw,halfGrade,range;
    Real before,after,span,north,sizeDraw,buildDraw,strideDraw,bob,elevation;
    Trajectory curveE(previous=prevE,first=e0,last=e1,following=nextE,before=before,span=span,after=after,t=fraction);
    Trajectory curveN(previous=prevN,first=n0,last=n1,following=nextN,before=before,span=span,after=after,t=fraction);
    Trajectory curveU(previous=prevU,first=u0,last=u1,following=nextU,before=before,span=span,after=after,t=fraction);
  equation
    fraction=min(1,max(0,(station-s0)/max(.001,s1-s0)));
    odometer=travel0+fraction*(travel1-travel0);
    // Times are monotone inside each lap. Wrap at the repeated closing point.
    span=max(.001,s1-s0);
    before=noEvent(if prevS>=s1 then (if prevS<=s1 then 0 else s0+length-prevS) else s0-prevS);
    after=noEvent(if nextS<=s0 then (if nextS>=s0 then 0 else nextS+length-s1) else nextS-s1);
    x=curveE.position;
    de=curveE.tangent;
    north=curveN.position;
    dn=curveN.tangent;
    elevation=curveU.position;
    du=curveU.tangent;
    z=-north;
    run=sqrt(de^2+dn^2);
    // The Momentum actor faces +Z and remains upright. The sedan faces -Z and follows the grade.
    halfYaw=noEvent(if run<.001 then 0 elseif walk>0 then .5*atan2(de,-dn) else .5*atan2(-de,dn));
    halfGrade=noEvent(if walk>0 then 0 else .5*atan2(du,max(.001,run)));
    qx=cos(halfYaw)*sin(halfGrade);
    qy=sin(halfYaw)*cos(halfGrade);
    qz=-sin(halfYaw)*sin(halfGrade);
    qw=cos(halfYaw)*cos(halfGrade);
    sizeDraw=wardrobeState(seed-65536*noEvent(floor(seed/65536)));
    buildDraw=wardrobeState(wardrobeState(wardrobeState(wardrobeState(sizeDraw))));
    strideDraw=wardrobeState(buildDraw);
    height=1+walk*(sizeDraw/65536-.5)*.19;
    width=height*(1+walk*(buildDraw/65536-.5)*.30);
    depth=height*(1+walk*(buildDraw/65536-.5)*.36);
    phase=gaitPhase(travel,1.72*height)+2*pi*strideDraw/65536;
    walking=gaitWeight(speed)*(.89+.20*strideDraw/65536);
    // The ankle is furthest from the pelvis at mid-stance. Lower the
    // pelvis at heel contact so the extended heel still meets the walk.
    bob=-walk*height*(.003+.016*walking^2*sin(phase)^2);
    y=elevation+bob;
    range=noEvent(if walk>0 then 220 else 560);
    visible=noEvent(if (x-eyeX)^2+(y-eyeY)^2+(z-eyeZ)^2<=range^2 then 1 else 0);
  end Pose;

  function coordinate
    input Real part,side;
    input Real lean,hip,thigh,shin,arm,forearm;
    input Integer axis;
    output Real result;
  algorithm
    result:=if axis==1 then (if part==1 then .30*sin(lean) elseif part==2 then .62*sin(lean)+.10*sin(.5*lean)
      elseif part==3 then -.21*sin(thigh) elseif part==4 then -.42*sin(thigh)-.21*sin(shin)
      elseif part==5 then .51*sin(lean)-.147*sin(arm) else .51*sin(lean)-.294*sin(arm)-.14*sin(forearm))
      elseif axis==2 then (if part<=2 then 0 elseif part<=4 then side*.097 else side*.209)
      elseif axis==3 then (if part==1 then hip+.30*cos(lean) elseif part==2 then hip+.62*cos(lean)+.10*cos(.5*lean)
      elseif part==3 then hip-.21*cos(thigh) elseif part==4 then hip-.42*cos(thigh)-.21*cos(shin)
      elseif part==5 then hip+.51*cos(lean)-.147*cos(arm) else hip+.51*cos(lean)-.294*cos(arm)-.14*cos(forearm))
      else (if part==1 then lean elseif part==2 then .5*lean elseif part==3 then thigh
      elseif part==4 then shin elseif part==5 then arm else forearm);
  end coordinate;
  function segment "Actor link centre in forward/left/up metres and pitch about the left axis"
    input Real index,stride;
    input Boolean riding;
    input Real hike;
    output Real pose[4];
  protected
    Real side,part,lean,hip,thigh,shin,arm,forearm;
  algorithm
    side:=if index<7 then 1 else -1;
    part:=if index<7 then index else index-4;
    lean:=if riding then -.85*min(1,max(0,hike))-.06 else .025;
    hip:=if riding then .09 else .86;
    thigh:=if riding then -1.42 else side*stride;
    shin:=if riding then -.10-1.05*hike else thigh+.55*max(0,-thigh);
    arm:=if riding then -.47 else -.68*thigh;
    forearm:=arm-(if riding then 1.04 else .28);
    pose:={coordinate(part,side,lean,hip,thigh,shin,arm,forearm,axis) for axis in 1:4};
  end segment;

  function gaitPhase "One cycle per stride length of the actor"
    input Real distance,stature;
    output Real phase;
  algorithm
    phase:=2*pi*distance/(.78*stature);
  end gaitPhase;

  function gaitWeight
    input Real speed;
    output Real walk;
  algorithm
    walk:=min(1,max(0,speed/.75));
  end gaitWeight;

  function angle "Momentum offsets from the bind pose, shared with Actor.Walker and Actor.Rider"
    input Real part,side,phase,walk,sit,hike;
    input Integer axis "Pitch or roll";
    output Real value;
  protected
    Real sway,stroke,fold,flex,reach,toe,arm;
  algorithm
    sway:=side*sin(phase);
    // The knee folds on the recovering side. A nearly linear stance stroke
    // limits sliding while the other shoe clears the ground.
    stroke:=sway*(.72+.28*sway^2);
    fold:=max(0,side*cos(phase+.32));
    flex:=walk*(.11+.86*fold^2+.085*max(0,sway)^2);
    reach:=walk*(.385*stroke+.28*fold^2+.012);
    toe:=walk*(.37*max(0,-sway)^3-.19*max(0,sway)^3+.30*fold^2);
    arm:=side*sin(phase-.16);
    // The bind forearm points both outward and forward. Lower the arm so the
    // wrist hangs below the elbow and swings opposite the advancing hip.
    value:=if axis==1 then (if part==1 then 0 elseif part==2 then walk*(.061+.009*cos(2*phase))-.58*sit*hike
      elseif part==3 then -reach-1.42*sit
      elseif part==4 then flex+sit*(1.43-.93*hike)
      elseif part==5 then toe+reach-flex-.06*sit
      elseif part==6 then .20+.34*walk*arm-.52*sit
      elseif part==7 then .19-walk*(.09+.26*max(0,-arm))-1.27*sit else .29-.21*sit)
      else (if part==1 then .024*walk*sin(phase) elseif part==2 then -.037*walk*sin(phase)
      elseif part==3 then -side*.10
      elseif part==6 then -side*(.61+.04*walk*max(0,-sway)-.01*sit)
      elseif part==7 then -side*.19*(1-sit) elseif part==8 then side*.126*(1-sit) else 0);
  end angle;

  model WalkerJoint "One skinned joint in the actor's local ZXY rotation order"
    input Real channel,phase,walking;
    output Real qx,qy,qz,qw;
  protected
    Real pitch,roll,twist,side,part;
  equation
    side=noEvent(if channel<9 then 1 else -1);
    part=noEvent(if channel<9 then channel else channel-6);
    pitch=.5*angle(part,side,phase,walking,0,0,1);
    roll=.5*angle(part,side,phase,walking,0,0,2);
    // Shoulder rotation opposes the pelvis, the feet continue along the route.
    twist=.5*walking*sin(phase)*noEvent(if part<1.5 then -.055 elseif part<2.5 then .128 elseif part<3.5 then .055 else 0);
    qx=cos(roll)*sin(pitch)*cos(twist)-sin(roll)*cos(pitch)*sin(twist);
    qy=sin(roll)*sin(pitch)*cos(twist)+cos(roll)*cos(pitch)*sin(twist);
    qz=sin(roll)*cos(pitch)*cos(twist)+cos(roll)*sin(pitch)*sin(twist);
    qw=cos(roll)*cos(pitch)*cos(twist)-sin(roll)*sin(pitch)*sin(twist);
  end WalkerJoint;

  function wardrobeState "Next categorical draw for an Actor appearance"
    input Real previous;
    output Real state;
  protected
    Real next;
  algorithm
    next:=25173*previous+13849;
    state:=next-65536*floor(next/65536);
  end wardrobeState;

  model WalkerLook "Default Actor appearance choices at a stable route seed"
    input Real seed;
    output Real body,outfit,color,hair,brows,hairColor,skin,eyes,denim,shoes;
    output Real complexion,alternate "Zero preserves the Actor wardrobe swatch";
    output Real jaw;
  protected
    Real s1,s2,s3,s4,s5,s6,s7,s8,s9,s10,s11,s12;
  equation
    s1=wardrobeState(seed-65536*noEvent(floor(seed/65536)));
    s2=wardrobeState(s1);
    s3=wardrobeState(s2);
    s4=wardrobeState(s3);
    s5=wardrobeState(s4);
    s6=wardrobeState(s5);
    s7=wardrobeState(s6);
    s8=wardrobeState(s7);
    s9=wardrobeState(s8);
    s10=wardrobeState(s9);
    s11=wardrobeState(s10);
    s12=wardrobeState(s11);
    body=1+noEvent(floor(2*s1/65536));
    outfit=1+noEvent(floor(2*s2/65536));
    color=1+noEvent(floor(5*s3/65536));
    hair=1+noEvent(floor(7*s4/65536));
    brows=1+noEvent(floor(3*s8/65536));
    hairColor=1+noEvent(floor(6*s10/65536));
    skin=1+noEvent(floor(3*s11/65536));
    eyes=1+noEvent(floor(4*s12/65536));
    jaw=noEvent(floor(3*s6/65536))-1;
    // Skin and textile atlases already carry their own shadows and dyes.
    complexion=noEvent(if skin<1.5 and s9<32768 then 16368290 elseif skin<1.5 then 15906442
      elseif skin<2.5 and s9<32768 then 0 elseif skin<2.5 then 12680534
      elseif s9<32768 then 10380615 else 8080439);
    alternate=noEvent(if s8<37600 then 0 elseif s8<45800 then 14977634
      elseif s8<52100 then 11717351 elseif s8<59000 then 14933185 else 4610434);
    denim=noEvent(if s6<14200 then 4347767 elseif s6<29500 then 5471916
      elseif s6<43100 then 8890305 elseif s6<57300 then 5262418 else 12624770);
    shoes=noEvent(if s7<17600 then 6638390 elseif s7<33700 then 3621975
      elseif s7<49700 then 3420460 else 14736071);
  end WalkerLook;

  function garmentMargin "Depth of the body under the garment, in the neutral Momentum pose"
    input Real x,height,outfit;
    output Real margin;
  protected
    Real side;
  algorithm
    side:=abs(x);
    margin:=max(min(.24-height,.30-side),max(min(1.17-height,.25-side),
      max(min(1.395-height,.165-side),
      min(min(height-.96,1.435-height),(if outfit==2 then .49 else .261)-side))));
  end garmentMargin;

  model WalkerFabric "Hide clothed skin and give the garment the default Actor ease"
    input Real x,y,z,nx,ny,nz,outfit,cloth,ocular,iris,lash,jaw,body;
    output Real fx,fy,fz,covered;
  protected
    Real ease,chin,waist,socket;
  equation
    // Fit skin and clothing together in the unscaled Momentum bind frame.
    chin=jaw*max(0,1-abs(y-1.55)/.052);
    waist=(body-1.5)*max(0,1-abs(y-1.125)/.245);
    ease=.010*cloth;
    // Seat the donor eyes inside the eyelids. Preserve the iris aspect.
    socket=ocular*(1-iris);
    fx=x*(1+.105*chin-.16*waist)+ease*nx;
    fy=y+ease*ny+socket*(1.622-y)*.48+lash*.003;
    fz=z*(1-.11*waist)+ease*nz-.0032*ocular-.003*lash;
    covered=noEvent(if garmentMargin(x,y,outfit)>0 then 1 else 0);
  end WalkerFabric;
  annotation(Documentation(info="<html>
<p>Within one generation, <code>Admission</code> requires an increasing tick and nondecreasing
simulation time. A newer generation starts fresh interpolation history, even when its clock
starts again at zero.</p>
</html>"));
end StreetView;
