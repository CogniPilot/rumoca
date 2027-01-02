// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.SeaRaySundancer320;
package Rig "Sundancer hardware measured in metres in forward, port, up coordinates"
  constant Real panels[7,6]=[2.22,0,-2.01,1.19,1.22,1.06;2.43,-.44,1.79,2.9,1.07,.78;
    .953,.079,1.18,2.85,1.52,1.19;1.003,.064,2.85,4.30,1.19,.75;
    .99,.065,4.30,5.48,.75,.01;.54,0,-3.70,1.18,1.06,1.12;.203,0,-4.53,-3.57,1.04,1.24]
    "Opaque searchlight blockers: elevation, slope, station limits and two half beams";

  constant Real lightRow[3,7]=[-3.02,.90,-.86,1.52,1.36,.95,.61;
    -.70,.99,-.95,1.55,1.29,.96,.34;2,.79,-.76,1.46,1.16,.82,.27]
    "Paired submerged glow lobes with a centre, three radii and a weight";

  constant Real lenses[5,4]=[-3.58,.63,0,0;-2.75,.65,1,0;-.20,.63,0,0;1.59,.57,0,1;3.66,.44,0,0]
    "Station, beam fraction and flood optics on starboard and port";
  constant Real ports[3,7]=[3.82,-1,.24,.034,8.63,0,-2.901;
    -.38,1,.79,.048,-.38,7.4,-3.20;-.38,-1,.79,.048,-.38,-7.4,-3.20]
    "Bottom cameras at bow, port, starboard. Station, side, fraction, clearance and target";
  constant Real centreline[2,6]=[-3.805,.03,-.426,-9.98,.03,-3.02;.45,0,-.88,.45,0,-2]
    "Fixed stern and keel camera positions and targets";
  constant Real drives[5]={.40,.58,-3.74,-.84,.37}
    "Propeller diameter, shaft half spacing, transom, shaft elevation and axle offset";
  constant Real driveLeg[8,4]=[-.148,.068,.104,.032;-.06,.061,.218,.068;.03,.085,.258,.095;
    .24,.111,.291,.090;.43,.119,.318,.101;.66,.147,.324,.118;.762,.169,.262,.110;.842,.174,.220,.082]
    "Height, leading edge relative to axle offset, chord and half thickness";
  constant Real board[2,1]=[-1;1] "Starboard, then port";
  constant Real mesh[2]={8,.20} "Stem bisections and maximum longitudinal mesh spacing in metres";

  model Survey "Hull geometry for the deck sight line and water mask"
    output Real sections[12,4]=Rumoca.Marine.Sailing.CruiserGeometry.stations;
    output Real decks[7,6]=panels;
    output Real lobes[3,7]=lightRow;
    output Real plating[8,2]=Rumoca.Marine.Sailing.CruiserGeometry.section;
    output Real fixtures[5,4]=lenses;
    output Real cameras[3,7]=ports;
    output Real fixedCameras[2,6]=centreline;
    output Real drive[5]=drives;
    output Real strut[8,4]=driveLeg;
    output Real sides[2,1]=board;
    output Real refinement[2]=mesh;
  end Survey;

  model BeamPath "A deck hit blocks the searchlight cone and its reflection on the water"
    input Real x,y,z,endX,endY,endZ;
    output Real visible;
  protected
    Rumoca.Rendering.CruiserWater.CruiserDeck panel[7];
  equation
    for i in 1:7 loop
      panel[i].x=x;
      panel[i].y=y;
      panel[i].z=z;
      panel[i].endX=endX;
      panel[i].endY=endY;
      panel[i].endZ=endZ;
      panel[i].base=panels[i,1];
      panel[i].slope=panels[i,2];
      panel[i].x0=panels[i,3];
      panel[i].x1=panels[i,4];
      panel[i].w0=panels[i,5];
      panel[i].w1=panels[i,6];
    end for;
    visible=1-max(panel.blocked);
  end BeamPath;

  model CruiserLight "Visible part of the searchlight cone, in hull coordinates"
    input Real x,y,z,endX,endY,endZ,position;
    output Real red,green,blue,coverage;
  protected
    BeamPath path(x=x,y=y,z=z,endX=endX,endY=endY,endZ=endZ);
    Rumoca.Rendering.CruiserWater.CruiserBeam cone(position=position);
  equation
    red=cone.red;
    green=cone.green;
    blue=cone.blue;
    coverage=path.visible*cone.opacity;
  end CruiserLight;

  model CruiserGlare "Combined underwater fixtures and deck-clipped searchlight on the surface"
    import Rumoca.Rendering.SubmergedLamp;
    input Real east,north,up,originE,originN,originU,yaw,roll,pitch;
    input Real bearing,elevation,beam,glow,pivotX,pivotY,pivotZ,under,daylight;
    output Real red,green,blue;
  protected
    Rumoca.Rendering.CruiserWater.CruiserLocal p(east=east,north=north,up=up,
      originE=originE,originN=originN,originU=originU,yaw=yaw,roll=roll,pitch=pitch);
    SubmergedLamp.LampRange reach(x=east,y=north,originX=originE,originY=originN,beam=beam,glow=glow,under=under);
    SubmergedLamp.LampSurface fixture[2,3];
    SubmergedLamp.LampAim aim(bearing=bearing,elevation=elevation,pivotX=pivotX,pivotY=pivotY,
      pivotZ=pivotZ,x=p.forward,y=p.port,z=p.vertical);
    BeamPath path(x=aim.lensX,y=aim.lensY,z=aim.lensZ,endX=p.forward,endY=p.port,endZ=p.vertical);
    SubmergedLamp.LampSurfaceColor lit(daylight=daylight,under=under,
      glow=reach.fixture*sum(fixture.scatter),directBeam=reach.light*aim.gain*path.visible);
  equation
    for i in 1:2, j in 1:3 loop
      fixture[i,j].x=p.forward;
      fixture[i,j].y=p.port;
      fixture[i,j].z=p.vertical;
      fixture[i,j].side=board[i,1];
      fixture[i,j].cx=lightRow[j,1];
      fixture[i,j].cy=lightRow[j,2];
      fixture[i,j].cz=lightRow[j,3];
      fixture[i,j].rx=lightRow[j,4];
      fixture[i,j].ry=lightRow[j,5];
      fixture[i,j].rz=lightRow[j,6];
      fixture[i,j].weight=lightRow[j,7];
    end for;
    red=lit.red;
    green=lit.green;
    blue=lit.blue;
  end CruiserGlare;

  model HullSection "Interpolate the measured deadrise and deck height at a waterline station"
    import Rumoca.Marine.Sailing.CruiserGeometry.stations;
    input Real station,z;
    output Real stem,width,top,keel;
  protected
    Real beam[12],deck[12],bottom[12];
    Rumoca.Rendering.CruiserWater.CruiserStation span[11];
    Rumoca.Rendering.CruiserWater.CruiserSection plate(station=station,z=z,halfBeam=beam[12],
      top=top,keel=keel,bow=stations[12,1]);
  equation
    beam[1]=stations[1,2];
    deck[1]=stations[1,3];
    bottom[1]=stations[1,4];
    for i in 1:11 loop
      span[i].station=station;
      span[i].x0=stations[i,1];
      span[i].w0=stations[i,2];
      span[i].t0=stations[i,3];
      span[i].k0=stations[i,4];
      span[i].x1=stations[i+1,1];
      span[i].w1=stations[i+1,2];
      span[i].t1=stations[i+1,3];
      span[i].k1=stations[i+1,4];
      beam[i+1]=noEvent(if station>stations[i,1] then span[i].halfBeam else beam[i]);
      deck[i+1]=noEvent(if station>stations[i,1] then span[i].top else deck[i]);
      bottom[i+1]=noEvent(if station>stations[i,1] then span[i].keel else bottom[i]);
    end for;
    top=deck[12];
    keel=bottom[12];
    stem=plate.stem;
    width=plate.width;
  end HullSection;

  model CruiserBracket "Start a stem search only within the water mask at the raked bow"
    import Rumoca.Marine.Sailing.CruiserGeometry.stations;
    import Rumoca.Rendering.CruiserWater;
    input Real east,north,up,originE,originN,originU,yaw,roll,pitch;
    output Real lower,upper,station,mode "Mode is negative outside, zero aft and positive for refinement";
  protected
    CruiserWater.CruiserLocal p(east=east,north=north,up=up,originE=originE,originN=originN,
      originU=originU,yaw=yaw,roll=roll,pitch=pitch);
    CruiserWater.CruiserMask mask(x=p.forward,y=p.port,z=p.vertical,stern=stations[1,1],bow=stations[12,1]);
    CruiserWater.CruiserSection bow(station=stations[12,1],z=p.vertical,halfBeam=stations[12,2],
      top=stations[12,3],keel=stations[12,4],bow=stations[12,1]);
    CruiserWater.CruiserStem search(x=p.forward,bow=stations[12,1],stem=bow.stem);
  equation
    lower=search.lower;
    upper=search.upper;
    station=noEvent(if mask.search>0 then search.probe else p.forward);
    mode=noEvent(if mask.inside==0 or (mask.search>0 and search.valid==0) then -1 else mask.search);
  end CruiserBracket;

  model CruiserRefine "Advance the stem search by one bisection at constant water height"
    import Rumoca.Rendering.CruiserWater;
    input Real east,north,up,originE,originN,originU,yaw,roll,pitch,lo,hi,probe;
    output Real lower,upper,station,mode;
  protected
    CruiserWater.CruiserLocal p(east=east,north=north,up=up,originE=originE,originN=originN,
      originU=originU,yaw=yaw,roll=roll,pitch=pitch);
    HullSection section(station=probe,z=p.vertical);
    CruiserWater.CruiserBisect step(x=p.forward,lo=lo,hi=hi,middle=probe,stem=section.stem);
  equation
    lower=step.lower;
    upper=step.upper;
    station=step.probe;
    mode=1;
  end CruiserRefine;

  model CruiserWaterContact "Water exclusion at the solved station and wash over the swim platform"
    import Rumoca.Marine.Sailing.CruiserGeometry.stations;
    import Rumoca.Rendering.CruiserWater;
    input Real east,north,up,eyeE,eyeN,eyeU,originE,originN,originU,yaw,roll,pitch,station,mode;
    output Real excluded,opacity,bend;
  protected
    CruiserWater.CruiserLocal p(east=east,north=north,up=up,originE=originE,originN=originN,
      originU=originU,yaw=yaw,roll=roll,pitch=pitch);
    CruiserWater.CruiserLocal ray(east=eyeE,north=eyeN,up=eyeU,originE=0,originN=0,originU=0,
      yaw=yaw,roll=roll,pitch=pitch);
    CruiserWater.CruiserMask mask(x=p.forward,y=p.port,z=p.vertical,stern=stations[1,1],bow=stations[12,1]);
    CruiserWater.CruiserPlatform wash(x=p.forward,y=p.port,z=p.vertical,
      viewX=ray.forward,viewY=ray.port,viewZ=ray.vertical);
    HullSection section(station=station,z=p.vertical);
    CruiserWater.CruiserInside hull(x=p.forward,y=p.port,z=p.vertical,stern=stations[1,1],
      transomBeam=stations[1,2],width=section.width,top=section.top,keel=section.keel);
  equation
    excluded=noEvent(if mode>=0 then hull.excluded else 0);
    opacity=noEvent(if mask.platform>0 then wash.opacity else 1);
    bend=noEvent(if mask.platform>0 then wash.bend else 1);
  end CruiserWaterContact;
  annotation(Documentation(info="<html>
<p>Read hull locations in metres along forward, port and up axes. Each row of
<code>lightRow</code> contains a centre, three radii and a weight. The separate
<code>panels</code> table describes opaque surfaces that can block the light.</p>
</html>"));
end Rig;
