// SPDX-License-Identifier: Apache-2.0
within Rumoca.Marine.Sailing;
package WindTunnel "Yacht Research Unit wind tunnel and AC33 pressure experiment"

  model Section "Clear jet in metres. The model station is x=0, x follows the jet, z points up"
    parameter Real width=7, height=3.5, sidewallEnd=-3.5, roofEnd=2.25, floorEnd=2.25;
    parameter Real plateWidth=2.44, plateThickness=0.009, plateTop=0.6;
    parameter Real mainsailTop=2.845, genoaTop=2.470, dynamicPressure=32.5, turbulenceIntensity=0.03;
  end Section;

  model Layout "Jet, approach and fan dimensions"
    parameter Real approachLength=15, deckHeight=0.57, deckWidth=8.15, fanDiameter=3, fanPowerKW=45;
    parameter Real fanFace=-22.1, honeycombDepth=1, reportedTopSpeedKmh=50;
  end Layout;

  model Finishes "Surface swatches, packed sRGB"
    parameter Integer floor=4615302, wall=12621419, beam=2184064, edge=12239293, concrete=7106926;
    parameter Integer vane=14867659, housing=3767206, blade=12424486, screen=6910059, sign=15986404;
    parameter Integer deck=15657178, wood=12295022, black=2238510, sail=8553602, cable=10397350;
    parameter Integer tape=8421240, tap=3552821, pvc=12044491, manifold=3423040, band=13089178;
  end Finishes;

  model Taps "Viola, Gauvain and Flay (2010), AC33 rigid sail pressure taps from foot to head"
    // https://www.flair.monash.edu.au/intranet/proceedings/17afmc_proceedings/PDF/242_Paper.pdf
    parameter Integer Mainsail[4]={14,13,11,9}, Genoa[4]={15,11,8,7};
  end Taps;

  model Parts "Facility component labels, finish keys and visibility groups"
    parameter String slab[3]={"Lab slab","concrete","shell"};
    parameter String deck[3]={"Raised blue test deck","floor","shell"};
    parameter String approach[3]={"Approach floor","wall","shell"};
    parameter String canopy[3]={"Open jet blue canopy","floor","roof"};
    parameter String ceiling[3]={"Approach ceiling","wall","roof"};
    parameter String fascia[3]={"Blue fascia","beam","roof"};
    parameter String step[3]={"Raised entrance step","floor","shell"};
    parameter String sign[3]={"Tunnel nameplate","sign","shell"};
    parameter String lining[3]={"Plywood approach lining","wall","approach-wall"};
    parameter String rail[3]={"Approach base rail","wood","shell"};
    parameter String upright[3]={"Approach timber upright","wood","shell"};
    parameter String girder[3]={"Canopy side girder","beam","roof"};
    parameter String column[3]={"Blue canopy column","beam","shell"};
    parameter String foot[3]={"Column foot plate","beam","shell"};
    parameter String brace[3]={"Splayed canopy brace","beam","shell"};
    parameter String braceFoot[3]={"Canopy brace foot plate","beam","shell"};
    parameter String tie[3]={"Brace tie","beam","shell"};
    parameter String timber[3]={"Canopy timber crossmember","wood","roof"};
    parameter String vane[3]={"Flexible turning vane","vane","vanes"};
    parameter String profile[3]={"Flow profile bar","black","shell"};
    parameter String cable[3]={"Vane adjustment line","cable","vanes"};
    parameter String bell[3]={"Blue fan bellmouth","housing","fans"};
    parameter String rim[3]={"Pale inlet rim and fan duct","edge","fans"};
    parameter String seam[3]={"Fan housing circumferential seam","beam","fans"};
    parameter String hub[3]={"Fan rotor hub","black","fans"};
    parameter String blade[3]={"Pitched yellow fan blade","blade","fans"};
    parameter String diagonal[3]={"Diagonal fan guard brace","edge","fans"};
    parameter String grille[3]={"Woven fan safety grille","screen","fans"};
    parameter String base[3]={"Blue fan base","housing","fans"};
    parameter String plenum[3]={"Plywood expansion plenum side","wall","approach-wall"};
    parameter String stringer[3]={"Expansion plenum timber stringer","wood","approach-wall"};
    parameter String bulkhead[3]={"Fan outlet bulkhead","wall","approach-wall"};
    parameter String plenumFloor[3]={"Expansion plenum floor","wall","shell"};
    parameter String plenumCeiling[3]={"Expansion plenum ceiling","wall","roof"};
    parameter String cells[3]={"Honeycomb straightener","screen","conditioning"};
    parameter String screen[3]={"Flow-conditioning mesh screen","screen","conditioning"};
    parameter String plate[3]={"Test plate","deck","fixture"};
    parameter String turntable[3]={"Recessed turntable","black","fixture"};
    parameter String pressureCase[3]={"Pressure transducer case","black","stations"};
    parameter String pressureLid[3]={"Pressure transducer lid","manifold","stations"};
    parameter String pressureManifold[3]={"Pressure manifold","manifold","stations"};
    parameter String mainsail[3]={"Mainsail","sail","sails"};
    parameter String genoa[3]={"Genoa","sail","sails"};
    parameter String mask[3]={" section ","tape","stations"};
    parameter String line[3]={" PVC pressure line ","pvc","stations"};
    parameter String bearer[3]={"Platform bearer","edge","fixture"};
    parameter String shoe[3]={"Platform foot","manifold","fixture"};
    parameter String leg[3]={"Platform leg","edge","fixture"};
  end Parts;

  model Workshop "Photographic estimates of supports, lining, fan profiles and mesh pitch"
    parameter Real slab[3]={36,16,0.24}, step[3]={0.72,2.65,0.22};
    parameter Real postFoot[3]={0.24,0.26,0.022}, braceFoot[3]={0.31,0.30,0.03};
    parameter Real railHeight[5]={0.32,0.78,1.47,2.28,3.13}, cableHeight[5]={0.035,0.74,1.55,2.38,3.46};
    parameter Real ties[2]={0.27,0.54}, crossmembers[4]={-2.32,-1.13,0.06,1.25};
    parameter Integer uprights=7, vanes=32, vaneRows=12, vaneSteps=4, ringSteps=64, blades=4, bladeSteps=4;
    parameter Real hubs[2]={-1.72,1.72}, hubHeight=1.53;
    parameter Real bell[6,2]={{0,1.55},{0.045,1.64},{0.18,1.73},{0.46,1.79},{1.18,1.70},{1.40,1.59}};
    parameter Real seams[4,2]={{0.18,1.728},{0.46,1.792},{0.82,1.748},{1.15,1.704}};
    parameter Real blade[4,4]={{0.23,0,0.12,0.19},{0.57,0.06,0.29,0.14},
      {0.98,0.13,0.41,0.09},{1.40,0.20,0.29,0.045}} "Radius, sweep, width and axial pitch";
    parameter Real fanBase[3]={1.61,7.08,0.40};
    parameter Integer gridHalf=32, cellRows=24, cellCols=43, cellSides=6, wireRows=70, wireCols=140;
    parameter Real corners[4,2]={{-1,-1},{1,-1},{1,1},{-1,1}};
    parameter Real faceOffset[2]={0.28,0.69};
  end Workshop;

  model Frame "Dimensions derived from the open jet and the raised deck"
    input Real sidewallEnd, floorEnd, roofEnd, width, height, approachLength, deckHeight;
    input Real fanFace, fanDiameter, honeycombDepth;
    output Real joinX, halfWidth, deckBottom, roofTop, deckX, deckLength, approachX, canopyX, canopyLength;
    output Real slabX, slabZ, stepX, stepY, stepZ, signX, signY, signBottom, signTop;
    output Real floorZ, floorDepth, roofZ, roofDepth, roofWidth, ceilingWidth, fasciaZ, fasciaDepth;
    output Real fasciaWidth, fasciaHeight, frontPost, rearPost, memberZ, memberWidth, profileX, profileWidth, cableX;
    output Real radius, inletX, outletX, seamHalf, hubA, hubB, hubRadius, baseX, baseZ, back, backWidth, backLow, backHigh;
    output Real stringerWidth, stringerEnd, stringerA, stringerB, guardRadius, cableRadius, stringerRadius;
  equation
    joinX=sidewallEnd-approachLength;
    halfWidth=width/2;
    deckBottom=-deckHeight;
    roofTop=height+0.23;
    deckX=(sidewallEnd+floorEnd)/2;
    deckLength=floorEnd-sidewallEnd;
    approachX=(joinX+sidewallEnd)/2;
    canopyX=(sidewallEnd+roofEnd)/2;
    canopyLength=roofEnd-sidewallEnd;
    slabX=-9; slabZ=deckBottom-0.12;
    stepX=floorEnd+0.36; stepY=0.12; stepZ=deckBottom+0.11;
    signX=floorEnd+0.002; signY=2.22; signBottom=-0.385; signTop=-0.133;
    floorZ=-0.10; floorDepth=0.20;
    roofZ=height+0.075; roofDepth=0.15; roofWidth=7.48; ceilingWidth=width+0.16;
    fasciaZ=height+0.19; fasciaDepth=0.18; fasciaWidth=roofWidth+0.16; fasciaHeight=0.38;
    frontPost=roofEnd-0.03; rearPost=sidewallEnd+0.07;
    memberZ=height+0.22; memberWidth=roofWidth+0.12;
    profileX=sidewallEnd-1.22; profileWidth=width+0.10; cableX=sidewallEnd-0.31;
    radius=fanDiameter/2;
    inletX=joinX-0.03; outletX=inletX+honeycombDepth;
    seamHalf=0.008; hubA=fanFace+0.41; hubB=fanFace+0.74; hubRadius=0.30;
    baseX=fanFace+0.72; baseZ=-0.36;
    back=fanFace+1.34; backWidth=3.19; backLow=-0.24; backHigh=3.18;
    stringerWidth=3.22; stringerEnd=halfWidth+0.04; stringerA=1.45; stringerB=1.69;
    guardRadius=0.025; cableRadius=0.006; stringerRadius=0.045;
  end Frame;

  model Support "Mirrored entrance posts, cross bracing and uprights"
    input Real side, roofWidth, deckWidth, roofTop, deckBottom, height, halfWidth, joinX, approachLength;
    input Real index, count, fraction;
    output Real postY, liningY, railY, uprightX, uprightY, uprightZ, uprightHeight, girderZ;
    output Real footY, braceY, braceZ, braceLength, tilt, plateZ, tieY, tieZ, tieLength;
  protected
    Real dy, dz, reach;
  equation
    postY=side*roofWidth/2;
    liningY=side*(halfWidth+0.045);
    railY=side*(halfWidth+0.06);
    uprightX=joinX+0.09+index*(approachLength-0.18)/(count-1);
    uprightY=side*(halfWidth+0.145);
    uprightZ=(height+deckBottom)/2;
    uprightHeight=height-deckBottom;
    girderZ=height+0.12;
    footY=side*(deckWidth/2+0.47);
    dy=postY-footY;
    dz=roofTop-deckBottom;
    braceY=(postY+footY)/2;
    braceZ=(roofTop+deckBottom)/2;
    braceLength=sqrt(dy^2+dz^2);
    tilt=-atan2(dy,dz);
    plateZ=deckBottom+0.015;
    reach=dy*(1-fraction);
    tieY=postY-reach/2;
    tieZ=deckBottom+fraction*dz;
    tieLength=abs(reach)+0.07;
  end Support;

  model Vane "Flexible turning vane twist and chord shape"
    input Real width, height, sidewallEnd, vane, vanes, row, rows, col, steps;
    output Real x, y, z;
  protected
    Real level, turn, chord;
  equation
    level=row/rows;
    turn=(-14+25*sqrt(level))*3.141592653589793/180;
    chord=col/steps;
    x=sidewallEnd-0.15-0.54*(1-chord);
    y=(vane-(vanes-1)/2)*width/vanes+0.54*sin(turn)*chord*chord;
    z=height*level;
  end Vane;

  model Ring "Rotational fan housing and its rectangular outlet return"
    input Real face, center, hub, offset, radius, steps, index, backWidth, backLow, backHigh;
    output Real x, y, z, edgeY, edgeZ;
  protected
    Real a, c, s, width, height, reach;
  equation
    a=6.283185307179586*index/steps;
    c=cos(a);
    s=sin(a);
    x=face+offset;
    y=center+radius*c;
    z=hub+radius*s;
    width=noEvent(if c>=0 then (if center<0 then -center else backWidth-center)
      elseif center<0 then backWidth+center else center);
    height=noEvent(if s>=0 then backHigh-hub else hub-backLow);
    reach=min(width/max(1e-8,abs(c)),height/max(1e-8,abs(s)));
    edgeY=center+reach*c;
    edgeZ=hub+reach*s;
  end Ring;

  model Blade "Swept fan blades with a pitched section"
    input Real face, center, hub, blade, blades, col, steps, radius, sweep, width, pitch;
    output Real x, y, z;
  protected
    Real u, angle;
  equation
    u=col/steps-0.5;
    angle=0.76+blade*6.283185307179586/blades+sweep+u*width/radius;
    x=face+0.52+u*pitch-0.07*(1-4*u*u);
    y=center+radius*cos(angle);
    z=hub+radius*sin(angle);
  end Blade;

  model Guard "Diagonal fan safety strips clipped to the circular intake"
    input Real face, center, hub, radius, sign, index, along, across;
    output Real x, y, z, braceX, braceY, braceZ;
  protected
    Real c, s, offset, length, d;
  equation
    c=cos(sign*3.141592653589793/4);
    s=sin(sign*3.141592653589793/4);
    offset=index*0.046;
    length=sqrt(max(0,radius^2-offset^2));
    d=offset+across*0.0015;
    x=face+0.065;
    y=center+along*length*c-d*s;
    z=hub+along*length*s+d*c;
    braceX=face+0.074;
    braceY=center+along*radius*c;
    braceZ=hub+along*radius*s;
  end Guard;

  model Cell "Open honeycomb tubes on a staggered grid, with an estimated cell pitch"
    input Real width, height, row, col, cols, side, sides;
    output Real includeCell, y, z;
  protected
    constant Real size=0.093;
    Real dy, center, level, angle;
  equation
    dy=sqrt(3)*size;
    center=noEvent((col-(cols-1)/2+0.5*(row-2*floor(row/2)))*dy);
    level=0.10+1.5*size*row;
    includeCell=noEvent(if abs(center)+dy/2<=width/2 and level+size<=height then 1 else 0);
    angle=6.283185307179586*(side+0.5)/sides;
    y=center+size*cos(angle);
    z=level+size*sin(angle);
  end Cell;

  model Screen "Fine horizontal and vertical conditioning strips"
    input Real width, height, row, rows, col, cols;
    output Real y, z, edgeY, edgeZ;
  equation
    y=-width/2+width*col/cols;
    z=height*row/rows;
    edgeY=y+0.002;
    edgeZ=z+0.002;
  end Screen;

  model Structure "Timber, lining and hardware sections"
    parameter Real lining=0.09, baseRail[3]={-0.12,0.22,0.24};
    parameter Real upright[2]={0.15,0.19}, girder[2]={0.16,0.24}, post[2]={0.12,0.16};
    parameter Real footZ=0.011, brace[2]={0.115,0.135}, tie[2]={0.095,0.085};
    parameter Real cross[2]={0.14,0.15}, bar[2]={0.085,0.065};
    parameter Real rimLead=0.22, rimRadius=1.55, outletRadius=1.59;
  end Structure;

  model Equipment "Test plate, turntable and pressure station locations"
    parameter Real yawDegrees=19;
    parameter Real slot[4]={-0.24,-0.04,-0.24,0.05};
    parameter Real turntable[3]={-0.011,0.004,1.43};
    parameter Real stations[2]={-0.63,0.56};
    parameter Real pressureCase[5]={0.18,0.093,0.43,0.30,0.15};
    parameter Real pressureLid[5]={0.18,0.174,0.44,0.31,0.013};
    parameter Real pressureManifold[5]={0.11,0.184,0.28,0.08,0.019};
    parameter Real legX[2]={-0.77,0.77}, legY[2]={-0.76,0.76};
    parameter Real shoe[3]={0.17,0.17,0.014}, rail[3]={1.86,0.075,0.055}, leg=0.068;
    parameter Real pipeRadius=0.0011;
    parameter Integer columns=13, taps[4]={1,2,3,4};
    parameter Real main[6,5]={{0.670,0.01,0.79,0.063,0.12},{1.05,0,0.74,0.063,0.13},
      {1.48,0.01,0.69,0.085,0.16},{1.91,0.025,0.57,0.072,0.19},
      {2.36,0.04,0.43,0.072,0.22},{2.845,0.07,0.33,0.055,0.24}}
      "Height, luff position, chord, camber ratio and twist angle";
    parameter Real genoa[6,5]={{0.6,-1.04,0.92,0.091,0.09},{0.93,-0.87,0.81,0.091,0.11},
      {1.30,-0.69,0.66,0.128,0.14},{1.69,-0.50,0.48,0.135,0.19},
      {2.10,-0.29,0.27,0.12,0.22},{2.47,-0.09,0.009,0.06,0.24}};
  end Equipment;

  model Platform "Vertical stack of the rotary base, four legs and plate"
    input Real plateWidth, plateTop, plateThickness, base, shoe, rail;
    output Real half, plateZ, bearerZ, shoeZ, legZ, length;
  protected
    Real underside, bottom, top;
  equation
    half=plateWidth/2;
    plateZ=plateTop-plateThickness/2;
    underside=plateTop-plateThickness;
    bearerZ=underside-rail/2;
    shoeZ=base+shoe/2;
    bottom=base+shoe;
    top=underside-rail;
    legZ=(bottom+top)/2;
    length=top-bottom;
  end Platform;

  model Plate "Plate rectangle clear of the central pressure pipe slot"
    input Real x0, x1, y0, y1;
    output Real x, y, width, depth;
  equation
    x=(x0+x1)/2;
    y=(y0+y1)/2;
    width=x1-x0;
    depth=y1-y0;
  end Plate;

  model Fixture "Clockwise rotation from the pressure fixture into tunnel coordinates"
    input Real x, y, yaw;
    output Real east, north;
  equation
    east=cos(yaw)*x+sin(yaw)*y;
    north=-sin(yaw)*x+cos(yaw)*y;
  end Fixture;

  model PaperPoint "FreeCAD coordinates in millimetres to published tunnel coordinates in metres"
    input Real aft, up, transverse, degrees, plateTop;
    output Real x, y, z, yaw;
  equation
    yaw=degrees*3.141592653589793/180;
    x=(aft*cos(yaw)-transverse*sin(yaw))/1000;
    y=(aft*sin(yaw)+transverse*cos(yaw))/1000;
    z=plateTop+up/1000;
  end PaperPoint;

  model Sail "Rigid pressure section and adhesive mask offsets"
    input Real height, luff, length, depth, angle, column, columns;
    output Real x, y, z, tapeY, tapeLow, tapeHigh;
  protected
    Real fraction, chord, camber;
  equation
    fraction=column/(columns-1);
    chord=length*fraction;
    camber=length*depth*4*fraction*(1-fraction);
    x=luff+chord*cos(angle);
    y=-0.08+chord*sin(angle)-camber;
    z=height;
    tapeY=y-0.002;
    tapeLow=z-0.012;
    tapeHigh=z+0.012;
  end Sail;

  model PressureRun "Pipe fan-out along the foot, then grouped into three manifold rows"
    input Real run, count, main, station;
    output Real fan, chord, row, entryX, entryY, endX, endY;
  protected
    Real fraction, bank, banks;
  equation
    fraction=(run+0.5)/count;
    fan=fraction-0.5;
    chord=0.03+0.94*fraction;
    entryX=noEvent(if main>0 then -0.095 else -0.194);
    entryY=noEvent(if main>0 then -0.095 else -0.14)+0.11*fan;
    bank=noEvent(floor(run/3));
    banks=noEvent(floor((count+2)/3));
    row=run-3*bank;
    endX=station+0.016*(bank-(banks-1)*0.5);
    endY=0.083+0.019*row;
  end PressureRun;

  model PressureLine "Control points from a sail to the slot and the transducer manifold"
    input Real x, y, z, main, fan, row, entryX, entryY, endX, endY;
    output Real firstZ, exitX, exitY, exitZ, routeX, routeY, routeZ, bendX, bendY, bendZ;
    output Real entryZ, lowX, lowY, lowZ, turnX, turnY, turnZ, endZ;
  equation
    firstZ=z+noEvent(if main>0 then 0 else 0.004);
    exitX=x-0.02;
    exitY=y-0.018;
    exitZ=z+noEvent(if main>0 then -0.024 else 0.019);
    routeX=x+(entryX-x)*0.44;
    routeY=y-0.055;
    routeZ=0.634+row*0.006;
    bendX=entryX+0.065;
    bendY=entryY-0.035;
    bendZ=0.623+row*0.003;
    entryZ=0.589;
    lowX=entryX+noEvent(if main>0 then 0.105 else -0.075);
    lowY=entryY-0.038;
    lowZ=0.41+0.09*fan;
    turnX=endX+noEvent(if main>0 then -0.18 else 0.18);
    turnY=endY-0.10;
    turnZ=0.23+row*0.024;
    endZ=0.196;
  end PressureLine;
  annotation(Documentation(info="<html>
<p>The AC33 rigid-sail experiment has four rows of pressure taps on each sail, ordered
from foot to head. <a href=\"modelica://Rumoca.Marine.Sailing.WindTunnel.Taps\">Taps</a>
gives the count at each station. The counts sum to 47 on the mainsail and 41 on the
genoa.</p>
<p><a href=\"modelica://Rumoca.Marine.Sailing.WindTunnel.PressureRun\">PressureRun</a> and
<a href=\"modelica://Rumoca.Marine.Sailing.WindTunnel.PressureLine\">PressureLine</a>
describe tubing routes between the sail and the manifold. Their coordinates describe
the apparatus.</p>
</html>"));
end WindTunnel;
