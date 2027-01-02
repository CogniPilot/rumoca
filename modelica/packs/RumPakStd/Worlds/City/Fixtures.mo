// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.City;
package Fixtures "Downtown street and building hardware, metres in the asset frame"

  model District "Road tile dimensions and conversion from the original kit"
    input Real kitLane;
    output Real laneWidth, junctionHalfSpan, avenueHalfSpan, sideStreetHalfSpan;
    output Real roadElevation, sidewalkRise, curbOffset, frontage, tileLength, authoredScale;
    output Real ground, riseScale, markingScale, stopHalfWidth, foundationY, lotHalfWidth, lotHalfDepth, quarterTurn;
  equation
    laneWidth=RumPakStd.Worlds.City.Layout.laneWidth;
    junctionHalfSpan=RumPakStd.Worlds.City.Layout.junctionHalfSpan;
    avenueHalfSpan=RumPakStd.Worlds.City.Layout.avenueHalfSpan;
    sideStreetHalfSpan=RumPakStd.Worlds.City.Layout.sideStreetHalfSpan;
    roadElevation=RumPakStd.Worlds.City.Layout.roadElevation;
    sidewalkRise=RumPakStd.Worlds.City.Layout.sidewalkRise;
    curbOffset=RumPakStd.Worlds.City.Layout.curbOffset;
    frontage=RumPakStd.Worlds.City.Layout.frontageOffset;
    tileLength=2*laneWidth;
    authoredScale=laneWidth/kitLane;
    ground=roadElevation+sidewalkRise;
    riseScale=sidewalkRise/0.15;
    markingScale=0.87*authoredScale;
    stopHalfWidth=0.42*laneWidth;
    foundationY=roadElevation-0.02;
    lotHalfWidth=(avenueHalfSpan-frontage)/2;
    lotHalfDepth=(sideStreetHalfSpan-frontage)/2;
    quarterTurn=3.141592653589793/2;
  end District;

  model Stair "Steel exterior escape with a narrow landing at alternate ends"
    parameter Real rise=2.94, run=3.12, width=1.17;
    parameter Integer steps=14, boards=7, balusters=13, posts=7, storeys=7;
    parameter Real mount[3]={0.15,4.3,-7.35};
    parameter Real railWidth=0.037, inset=0.025, top=0.88, bottom=-0.13;
    parameter Real landingEnd=-0.76, postPitch=0.125;
    parameter Real paint[4]={0.034,0.039,0.047,1}, metallic=0.32, roughness=0.56;
  end Stair;

  model Tread "Tread, landing board and upright stations"
    input Real index, steps, rise, run, width, balusters, postPitch, inset, top, bottom;
    output Real upperEnd, lowerEnd, uprightTop;
    output Real center, stepY, stepZ, boardZ, uprightY, uprightZ, postZ, outerEdge;
    output Real treadHeight, treadDepth, boardHeight, boardDepth;
  equation
    center=width*0.5;
    stepY=-index*rise/steps;
    stepZ=index*run/steps;
    boardZ=-index*0.115;
    uprightY=-index*rise/balusters;
    uprightZ=index*run/balusters;
    upperEnd=top-rise;
    lowerEnd=bottom-rise;
    uprightTop=top+uprightY;
    postZ=-index*postPitch;
    outerEdge=width-inset;
    treadHeight=0.035;
    treadDepth=0.19;
    boardHeight=0.038;
    boardDepth=0.10;
  end Tread;

  model Rail "Span and rotation of constant-section steel in a vertical plane"
    input Real startY, endY, startZ, endZ;
    output Real y, z, length, tilt;
  protected
    Real dy, dz;
  equation
    dy=endY-startY;
    dz=endZ-startZ;
    y=(startY+endY)*0.5;
    z=(startZ+endZ)*0.5;
    length=sqrt(dy*dy+dz*dz);
    tilt=atan2(dz,dy);
  end Rail;

  model Flight "Alternate the stair direction between storeys"
    input Real level, rise, run, baseY, baseZ;
    output Real y, z, scale;
  protected
    Real reverse;
  equation
    reverse=noEvent(level-2*floor(level/2));
    scale=1-2*reverse;
    y=baseY+level*rise;
    z=baseZ+reverse*run;
  end Flight;

  model Hardware "Fabrication profiles, mounting points and lamp photometry"
    parameter Real kitLane=3;
    parameter Integer directions=4, heads=1, bevelSegments=2;
    parameter String axes[2]={"NS","EW"};
    parameter Real streetSign[2]={0.88,0.275}, parkingSign[2]={0.66,0.22};
    parameter String streets[2]={"Market Street","Union Avenue"};
    parameter String labels[2]={"MARKET ST","UNION AVE"};
    parameter Real signBack[4]={0.91,0.30,0.035,0.018}, parkingBack[4]={0.69,0.245,0.028,0.014};
    parameter Real signPost[4]={0.032,0.038,2.8,20}, anchor[4]={0.38,0.06,0.38,0.012};
    parameter Real bolt[4]={0.023,0.023,0.03,6}, offsets[2]={-0.127,0.127};
    parameter Real pole[4]={0.071,0.112,5.72,24}, arm[4]={0.047,0.074,3.58,20};
    parameter Real collar[4]={0.104,0.104,0.115,24}, backplate[4]={0.44,1.12,0.070,0.035};
    parameter Real housing[4]={0.328,0.298,0.215,0.035}, rim[4]={0.113,0.113,0.025,32};
    parameter Real hood[5]={0.124,0.119,0.15,24,1}, lens[3]={0.105,28,16}, lensDepth=0.14;
    parameter Real lamp[4]={0.054,0.10,5.9,24}, lampHead[4]={0.57,0.139,0.282,0.058};
    parameter Real diffuser[4]={0.42,0.033,0.208,0.015}, pipe[3]={24,0.041,10};
    parameter Real curve[4,3]={{0,5.58,0},{0,6.46,0},{-0.78,6.44,0},{-1.35,6.44,0}};
    parameter Real headPoint[3]={-1.45,6.44,0}, lensPoint[3]={-1.49,6.35,0};
    parameter Real beamPoint[3]={-1.49,6.31,0}, beamAim=-0.38, beamColor[3]={1,0.78,0.58};
    parameter Real intensity=650, range=22, innerCone=0.47, outerCone=0.88;

    parameter Real stopHalfDepth=0.17;
    parameter Real windowInsets[5]={2.35,4.55,8.2,10.4,12.6};
    parameter Real guardScale[3]={0.73,0.70,0.73}, bushScale[3]={0.52,0.42,0.52};
    parameter Real landings[5]={7.5,10.5,13.5,16.5,19.5}, bakeryScale[3]={0.72,0.72,0.72};
  end Hardware;

  model Surfaces "Linear colour, metallic factor and roughness"
    parameter Real galvanized[5]={0.28,0.31,0.32,0.58,0.4}, dark[5]={0.037,0.043,0.041,0.24,0.48};
    parameter Real yellow[5]={0.62,0.26,0.028,0.13,0.34}, bezel[5]={0.026,0.029,0.025,0.1,0.49};
    parameter Real diffuser[5]={0.67,0.72,0.75,0,0.28}, emission[3]={0.92,0.73,0.52};
    parameter Real painted[5]={1,1,1,0.05,0.55};
    parameter String names[3]={"Red","Amber","Green"};
    parameter Real lenses[3,5]={{0.24,0.008,0.006,0.1,0.2},{0.3,0.095,0.004,0.1,0.2},{0.009,0.21,0.075,0.1,0.2}};
    parameter String street[2]={"#165f49","#fffdf0"}, parking[2]={"#f3eee1","#a72228"};
    parameter Real stopBar[4]={0.78,0.76,0.69,1}, foundation[4]={0.13,0.15,0.17,1};
    parameter Real paving[4]={0.4,0.38,0.34,1};
  end Surfaces;

  model Rotation "Unit rotation about the vertical"
    input Real yaw;
    output Real y, w;
  equation
    y=sin(yaw/2);
    w=cos(yaw/2);
  end Rotation;

  model Junction "Place an assembly on one of the four approaches"
    input Real direction, x, ground, z;
    output Real east, up, south, yaw;
  equation
    yaw=direction*3.141592653589793/2;
    east=x*cos(yaw)+z*sin(yaw);
    up=ground;
    south=z*cos(yaw)-x*sin(yaw);
  end Junction;

  model Sign "Paired, double-faced street signs"
    input Real direction, arm, side;
    output Real heading, labelIndex, y, backX, backZ, faceX, faceZ, faceYaw;
    output Real parkingY, parkingBack, parkingZ, reverseYaw;
  equation
    heading=arm*3.141592653589793/2;
    labelIndex=noEvent(direction+arm-2*floor((direction+arm)/2));
    y=2.64-arm*0.31;
    backX=0.026*sin(heading)*side;
    backZ=0.026*cos(heading)*side;
    faceX=0.046*sin(heading)*side;
    faceZ=0.046*cos(heading)*side;
    reverseYaw=(1-side)*3.141592653589793/2;
    faceYaw=heading+reverseYaw;
    parkingY=1.93;
    parkingBack=0.026*side;
    parkingZ=0.041*side;
  end Sign;

  model Signal "Mast, three-aspect signal and glare hood"
    input Real poleHeight, armLength, heads, head, row;
    output Real poleY, armX, collarY, x, center, y, plateZ, housingZ, gasketZ, visorZ, lensZ;
    output Real quarterTurn, hoodStart, hoodSweep;
  equation
    poleY=poleHeight/2;
    armX=-armLength/2;
    collarY=poleHeight-0.14;
    x=-armLength*(head+1)/heads;
    center=poleHeight-0.43;
    y=center+(1-row)*0.325;
    plateZ=0.065;
    housingZ=0.202;
    gasketZ=0.315;
    visorZ=0.389;
    lensZ=0.329;
    quarterTurn=3.141592653589793/2;
    hoodStart=3.141592653589793*0.39;
    hoodSweep=3.141592653589793*1.22;
  end Signal;

  model Street "Spacing and kerb clearances along each approach"
    input Real direction, curbOffset, junctionHalfSpan, avenueHalfSpan, sideStreetHalfSpan;
    input Real signHeight, lampHeight, foundation, boltHeight;
    output Real axis, signalX, signalZ, signX, signZ, signY, lampX, lampY, first, limit, pitch, plateY, boltY;
  equation
    axis=noEvent(direction-2*floor(direction/2));
    signalX=curbOffset+0.9;
    signalZ=-junctionHalfSpan+1.05;
    signX=curbOffset+0.55;
    signZ=junctionHalfSpan+1.4;
    signY=signHeight/2;
    lampX=curbOffset+0.63;
    lampY=lampHeight/2;
    first=junctionHalfSpan+9.3;
    limit=noEvent(if axis<0.5 then sideStreetHalfSpan else avenueHalfSpan)-3;
    pitch=19.2;
    plateY=foundation/2;
    boltY=foundation+boltHeight/2;
  end Street;

  model Beam "Rotate an emitter pointing down the negative depth axis toward the road"
    input Real aim;
    output Real x, y, w;
  protected
    Real inverseLength, lateral, downward;
  equation
    inverseLength=1/sqrt(aim*aim+1);
    lateral=aim*inverseLength;
    downward=-inverseLength;
    w=1/sqrt(downward*downward+lateral*lateral+1);
    x=downward*w;
    y=-lateral*w;
  end Beam;

  model Approach "Street tiles and lane markings relative to the surveyed crossing"
    input Real direction, crossingDepth, authoredScale, laneWidth, roadElevation;
    input Real junctionHalfSpan, tileLength, avenueHalfSpan, sideStreetHalfSpan;
    output Real limit, firstTile, laneCenter, firstStripe, stopOffset, stopY, stopWord, onlyWord, arrow, slowWord;
    output Real showStop, showOnly, showSlow, turn;
  protected
    Real crossing;
  equation
    limit=noEvent(if direction-2*floor(direction/2)<0.5 then sideStreetHalfSpan else avenueHalfSpan);
    firstTile=junctionHalfSpan+tileLength/2;
    laneCenter=laneWidth/2;
    crossing=crossingDepth*authoredScale;
    firstStripe=crossing+0.2;
    stopOffset=crossing+0.55;
    stopY=roadElevation+0.022;
    stopWord=crossing+2.25;
    onlyWord=crossing+5.85;
    arrow=crossing+3.2;
    slowWord=crossing+6;
    showStop=noEvent(if direction<0.5 then 1 else 0);
    showSlow=noEvent(if direction>2.5 then 1 else 0);
    showOnly=1-showStop-showSlow;
    turn=noEvent(if direction>1.5 then 1 else 0);
  end Approach;

  model Divider "Shorten the last dashed line tile at the street end"
    input Real start, limit, tileLength;
    output Real center, scale;
  protected
    Real length;
  equation
    length=min(tileLength,limit-start);
    center=start+length/2;
    scale=length/6;
  end Divider;

  model Block "Place corner buildings and pave the lot behind the frontage"
    input Real index, avenueHalfSpan, sideStreetHalfSpan, frontage, ground, lotHalfWidth, lotHalfDepth;
    input Real width, nearZ, farZ;
    output Real east, south, pavingX, pavingY, pavingZ, center, wall, side, heading, sideHeading;
    output Real avenueStart, streetStart, facadeZ, facadeX, garden, bakery;
  equation
    east=noEvent(if index>0.5 and index<2.5 then 1 else -1);
    south=noEvent(if index<1.5 then -1 else 1);
    pavingX=east*(avenueHalfSpan-lotHalfWidth);
    pavingY=ground-0.003;
    pavingZ=south*(sideStreetHalfSpan-lotHalfDepth);
    center=east*(frontage+width/2);
    side=center+width/2;
    wall=south*(frontage+farZ-0.045);
    heading=noEvent(if south<0 then 0 else 3.141592653589793);
    sideHeading=-east*3.141592653589793/2;
    avenueStart=frontage+width;
    streetStart=frontage+farZ-nearZ;
    facadeZ=south*frontage;
    facadeX=east*frontage;
    garden=noEvent(if index<0.5 then 1 else 0);
    bakery=noEvent(if abs(index-2)<0.5 then 1 else 0);
  end Block;

  model Facade "Position a measured mesh by its street-facing plane"
    input Real minX, maxX, minY, maxZ, widthScale, centerX, centerZ, heading, ground;
    output Real x, y, z;
  protected
    Real localCenter;
  equation
    localCenter=(minX+maxX)*widthScale/2;
    x=centerX-localCenter*cos(heading)-maxZ*sin(heading);
    y=ground-minY;
    z=centerZ+localCenter*sin(heading)-maxZ*cos(heading);
  end Facade;

  model Frontage "Scale adjacent buildings with a narrow expansion joint"
    input Real start, limit, count, total, edge, width, east, south, alongAvenue, facadeZ, facadeX;
    output Real scale, x, z, nextEdge;
  protected
    Real joint, span, center;
  equation
    joint=0.06;
    scale=(limit-start-joint*count)/total;
    span=width*scale;
    center=edge+joint+span/2;
    nextEdge=edge+(span+joint);
    x=noEvent(if alongAvenue>0.5 then east*center else facadeX);
    z=noEvent(if alongAvenue>0.5 then facadeZ else south*center);
  end Frontage;

  model Storefront "Source-edition signs and emergency stairs, plus the standard mounting point"
    input Real center, side, wall, ground, offsetX, offsetY, offsetZ;
    output Real gardenX, gardenY, bladeX, bladeY, escapeX, escapeZ, base, roof, bakeryY, awningY;
    output Real mountX, mountY, mountZ;
  equation
    gardenX=center+1.7;
    gardenY=ground+3.67;
    bladeX=side-2.1;
    bladeY=ground+9.25;
    escapeX=side+0.035;
    escapeZ=wall-4.35;
    base=ground+4.5;
    roof=ground+22.5;
    bakeryY=ground+3.6;
    awningY=ground-0.65;
    mountX=side+offsetX;
    mountY=ground+offsetY;
    mountZ=wall+offsetZ;
  end Storefront;

  model SideWindow "Keep the frame trim separated at the floor joins"
    input Real level, rise, side, wall, ground, inset, minY, maxY;
    output Real x, y, z, scale;
  equation
    x=side+0.255;
    y=ground+4.18+rise*level;
    z=wall-inset;
    scale=min(1,(rise-0.03)/(maxY-minY));
  end SideWindow;

  model Furniture "Utility covers, drains, planters and bollards"
    input Real east, south, curbOffset, frontage, roadElevation, junctionHalfSpan;
    output Real planterX, planterZ, bollardX, bollardZ, drainX, drainY, drainZ, manholeX, manholeY, manholeZ;
    output Real hasCover;
  protected
    Real offset;
  equation
    planterX=east*11;
    planterZ=south*6.8;
    offset=(curbOffset+frontage)/2;
    bollardX=east*offset;
    bollardZ=south*offset;
    drainX=east*(curbOffset-0.3);
    drainY=roadElevation-0.009;
    drainZ=south*(junctionHalfSpan+5.2);
    manholeX=east*2.25;
    manholeY=roadElevation-0.014;
    manholeZ=south*15;
    hasCover=noEvent(if east*south>0 then 1 else 0);
  end Furniture;

  model Tree "Alternate two tree silhouettes along both sides of the corner"
    input Real index, ordinal, site, alongAvenue, east, south, bollardX, bollardZ, ground, firstMinY, secondMinY;
    output Real species, x, y, z, heading, height, width;
  equation
    species=noEvent(index+ordinal-2*floor((index+ordinal)/2));
    height=noEvent(if species<0.5 then 0.88 else 0.72);
    width=0.68;
    heading=(index+ordinal)*0.83;
    x=noEvent(if alongAvenue>0.5 then east*site else bollardX);
    z=noEvent(if alongAvenue>0.5 then bollardZ else south*site);
    y=ground+0.055-noEvent(if species<0.5 then firstMinY else secondMinY)*height;
  end Tree;

  model Planting "Street tree clearances and planter fill"
    input Real index, junctionHalfSpan, avenueHalfSpan, sideStreetHalfSpan, ground, scale, minY;
    output Real first, pitch, avenueEnd, streetEnd, bushY, heading;
  equation
    first=junctionHalfSpan+4.2;
    pitch=9.6;
    avenueEnd=avenueHalfSpan-2;
    streetEnd=sideStreetHalfSpan-2;
    bushY=ground+0.25-scale*minY;
    heading=index*0.8;
  end Planting;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://RumPakStd.Worlds.City.Fixtures.District\">District</a> to
relate the kit's original lane width to the street dimensions in metres. Its road,
curb and sidewalk dimensions locate the street hardware. For ground height at a point
in the city's east, north, up frame, see
<a href=\"modelica://RumPakStd.Worlds.City.Layout.elevation\">elevation</a>.</p>
</html>"));
end Fixtures;
