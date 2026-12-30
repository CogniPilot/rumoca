// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model StreetProfile "Minimum surface elevation along an inferred overpass"
  input Real lower,ground "Lower deck and ground elevations at the crossing";
  input Real travel,plateau "Distance to the crossing and half length of its level part";
  input Real current,neighbor,edge "Station elevation, adjacent elevation and connecting length";
  output Real deck "Required surface elevation on the approach";
  output Real active "One within the search distance along connected streets";
  output Real limited "Raise this station sufficiently to respect the adjacent grade";
  output Real gradeLimit "Maximum approach gradient";
  output Real passes,threshold "Crest smoothing iterations and minimum effective rise";

  model Dimensions "Shared contact elevations and street section widths in metres"
    output Real pavementHeight,curbHeight,curbWidth,walkWidth;
    output Real slabDepth,parapetWidth,parapetHeight,rampLip;
  equation
    pavementHeight = 0.095;
    curbHeight = 0.145;
    curbWidth = 0.2;
    walkWidth = 1.9;
    slabDepth = 0.80;
    parapetWidth = 0.24;
    parapetHeight = 0.95;
    rampLip = 0.012;
  end Dimensions;

  model Crossing "Identify separated crossings and size the level part of the approach"
    input Real topLevel,lowLevel "Survey levels";
    input Real topKind,lowKind,lowDraped;
    input Real sine,cosine "Absolute sine and cosine of the crossing angle";
    input Real topWidth,lowWidth "Half pavement widths";
    input Real topEnd,lowEnd "Distances to the nearest endpoints of the two features";
    output Real accepted,plateau;
  protected
    Real inferred;
  equation
    // Some ordinary streets over a depressed interstate lack a level tag.
    inferred = noEvent(if abs(topLevel)<0.5 and abs(lowLevel)<0.5 and lowDraped>0.5
                  and topKind>0.5 and topKind<2.5 and lowKind<0.5 then 1 else 0);
    accepted = noEvent(if (topLevel>lowLevel or inferred>0.5) and abs(lowKind-3)>0.5
                  and sine>=0.17 and max(topEnd,lowEnd)>=1 then 1 else 0);
    plateau = (lowWidth+cosine*topWidth+2)/max(0.17,sine);
  end Crossing;

  model Bed "Terrain sample spacing and blending weights at one survey lattice point"
    input Real kind,step,width,spanLength;
    input Real along,across "Distances in the tangent and normal directions";
    output Real spacing,radius,alpha,weight;
  protected
    Real reach;
  equation
    spacing = noEvent(if kind<0.5 or kind>3.5 then 8 else 4);
    reach = max(step,0.55*spanLength);
    radius = width+1.5*step;
    alpha = min(1,max(0,min((radius-abs(across))/(1.5*step),2-abs(along)/reach)));
    weight = alpha/(1+0.08*along*along);
  end Bed;

  model Filter "Symmetric terrain samples reject isolated height spikes on a steady grade"
    input Real center,before1,after1,before2,after2,before3,after3;
    output Real level;
  protected
    Real a,b,c,median;
  equation
    a = (before1+after1)/2;
    b = (before2+after2)/2;
    c = (before3+after3)/2;
    median = max(min(a,b),min(max(a,b),c));
    level = 0.18*max(median-0.15,min(median+0.15,center))+0.82*median;
  end Filter;

  model Ease "Soften the join at the toe without cutting into bridge clearance"
    input Real left,middle,right,runLeft,runRight,leftBase,rightBase;
    output Real smoothed;
  protected
    Real chord;
  equation
    chord = (left*runRight+right*runLeft)/(runLeft+runRight);
    smoothed = noEvent(if left>leftBase or right>rightBase then max(middle,(middle+chord)/2) else middle);
  end Ease;

  model Adjacent "A neighboring strip of pavement in the same transverse section"
    input Real kind,otherKind,width,otherWidth,spacing,cosine,difference;
    output Real paired,overlap;
  protected
    Real shared;
  equation
    shared = noEvent(if abs(difference)<2.5 and spacing<width+otherWidth then 1 else 0);
    paired = noEvent(if shared>0.5 and kind<0.5 and otherKind<0.5 and cosine>0.90
                     then spacing else 0);
    overlap = noEvent(if shared>0.5 and (kind>3.5 or (kind<0.5 and otherKind>3.5)
                      or (kind>0.5 and kind<2.5 and cosine< -0.6))
                      then 1 else 0);
  end Adjacent;

  model Marking "One side of a roadway, with metric dash endpoints clipped to a mesh span"
    input Real kind,width,side "Positive side is left in the direction of travel";
    input Real adjacent,overlap,junction "Separation from a joining freeway, ramp and urban conflicts";
    input Real station,spanLength,oneway,lanes;
    output Real shoulder,edgeYellow,centerLine "Solid stripe offsets, negative for absent";
    output Real divider,dashYellow,dashStart,dashEnd;
    output Real lineRadius,lift;
  protected
    Real lane,innerDivider,paint,period,phase,dash;
  equation
    lane = min(3.60,max(2.8,(2*width-1.6)/3));
    paint = noEvent(if kind<0.5 or kind>3.5 or junction<0.5 then 1 else 0);
    // The central pair of dividers becomes one, then none, as two branches
    // converge. Only the left side of a branch owns the shared divider.
    innerDivider = noEvent(if adjacent<=0 or adjacent>=2*lane then lane/2
                    elseif adjacent>=lane and side>0 then adjacent/2 else -1);
    divider = noEvent(if paint<0.5 then -1
                       elseif oneway>0.5 and lanes>=3 then (width-0.35)/3
                       elseif oneway>0.5 and lanes>=2 and side>0 then 0
                       elseif oneway>0.5 and lanes>=1 then -1
                       elseif kind<0.5 then innerDivider
                       elseif kind<1.5 and width>=6.6 then (width-0.45)/2
                       elseif kind>1.5 and kind<2.5 and width>=4.1 and side>0 then 0
                       else -1);
    dashYellow = noEvent(if oneway<0.5 and kind>1.5 then 1 else 0);
    centerLine = noEvent(if oneway<0.5 and paint>0.5 and kind>0.5 and kind<1.5 then 0.14 else -1);
    shoulder = noEvent(if paint<0.5 or overlap>0.5 then -1
                       elseif kind<0.5 and adjacent>0 and adjacent<3*lane+0.45 then -1
                       elseif oneway>0.5 and lanes>0 then width-0.35
                       elseif kind<0.5 then 1.5*lane
                       elseif kind<1.5 or kind>3.5 then width-0.35 else -1);
    edgeYellow = noEvent(if side>0 and (oneway>0.5 or kind<0.5 or kind>3.5) then 1 else 0);
    lineRadius = noEvent(if kind<0.5 then 0.075 else 0.065);
    lift = 0.025;
    // A survey span is shorter than the unpainted interval, so there can
    // be at most one painted interval within it, including for negative stations.
    period = 12.20;
    dash = 3.05;
    phase = station-period*noEvent(floor(station/period));
    dashStart = min(1,noEvent(if phase<dash then 0 else (period-phase)/spanLength));
    dashEnd = min(1,noEvent(if phase<dash then (dash-phase)/spanLength else dashStart+dash/spanLength));
  end Marking;

  model ParkingPair "Neighboring vehicles across a parking aisle, allowing reversed headings"
    input Real busA,busB,curbA,curbB,dx,dz,yawA,yawB;
    output Real accepted,side,spacing;
  protected
    Real alignment,longitudinal;
    Stalls gap(bus=busA,spacing=spacing);
  equation
    alignment = abs(cos(yawA-yawB));
    side = dx*cos(yawA)+dz*sin(yawA);
    spacing = abs(side);
    longitudinal = abs(dx*sin(yawA)-dz*cos(yawA));
    accepted = noEvent(if max(curbA,curbB)<0.5 and abs(busA-busB)<0.5 and alignment>0.935
                      and longitudinal<0.85+0.12*spacing and gap.count>0 then 1 else 0);
  end ParkingPair;

  model ParkingRow "Principal axis of a set of mutually aligned parked vehicles in east and north"
    input Real count,xx,xy,yy "Centered sums of squares and products";
    input Real east,north "Sum of the vehicle heading vectors";
    input Real bus,longest;
    output Real accepted,axisX,axisY,depth,thickness,lift,red,green,blue;
  protected
    Real angle,heading,scatter;
  equation
    angle = noEvent(if xx+yy>0 then 0.5*atan2(2*xy,xx-yy) else 0);
    heading = noEvent(if north*cos(angle)-east*sin(angle)<0 then -1 else 1);
    axisX = heading*cos(angle);
    axisY = heading*sin(angle);
    scatter = (xx*axisY^2-2*xy*axisX*axisY+yy*axisX^2)/max(count,1);
    accepted = noEvent(if count>=3 and scatter<0.52 then 1 else 0);
    depth = noEvent(if bus>0.5 then longest+1.5 else max(5.55,longest+1.10));
    thickness = 0.115;
    lift = 0.022;
    red = 0.94;
    green = 0.615;
    blue = 0.066;
  end ParkingRow;

  model Stalls "Estimate one or two vacant places only between observed vehicles"
    input Real bus,spacing;
    output Real count,pitch;
  protected
    Real nominal,places;
  equation
    nominal = noEvent(if bus>0.5 then 3.9 else 2.75);
    places = max(1,noEvent(floor(spacing/nominal+0.5)));
    pitch = spacing/places;
    count = noEvent(if places<=3 and pitch>0.78*nominal and pitch<1.28*nominal then places else 0);
  end Stalls;

  model Fixture "Alternate lamps and hydrants at regular stations along local streets"
    input Real kind,road,station,length;
    output Real side,lamp;
  protected
    Real spacing,index,slot;
  equation
    spacing = noEvent(if kind<1.5 then 23 else 32);
    slot = noEvent(ceil((station-13)/spacing));
    index = slot+road;
    side = noEvent(if kind<0.5 or kind>2.5 or slot*spacing+13>=station+length then 0
      elseif index-2*floor(index/2)<0.5 then 1 else -1);
    lamp = noEvent(if index-5*floor(index/5)<0.5 then 0 else 1);
  end Fixture;

  model Luminaire "Shared position for the mast arm, diffuser and urban night light"
    input Real east,north,up,roadE,roadN,kind,road;
    output Real headE,headN,headU,sourceU,red,green,blue,power;
  protected
    Real sampleRoad,family,nominal,wear;
  equation
    headE = east+1.02*roadE;
    headN = north+1.02*roadN;
    headU = up+5.62;
    sourceU = headU-0.06;
    // A street shares one installation. Sodium lamps and warm LEDs are
    // common on residential streets. Allow slight output variation by pole.
    sampleRoad = (road+1)*0.61803398875;
    family = sampleRoad-noEvent(floor(sampleRoad))+noEvent(if kind<1.5 then 0.23 else 0);
    red = noEvent(if family<0.84 then 255 elseif family<1.04 then 241 else 222);
    green = noEvent(if family<0.20 then 164 elseif family<0.45 then 194
      elseif family<0.68 then 217 elseif family<0.84 then 236
      elseif family<1.04 then 243 else 232);
    blue = noEvent(if family<0.20 then 83 elseif family<0.45 then 130
      elseif family<0.68 then 163 elseif family<0.84 then 208 else 255);
    nominal = noEvent(if kind<1.5 then 1.68 else 1.12)+0.42*family;
    wear = 1+0.085*sin(east*0.54+north*1.31);
    power = nominal*wear;
  end Luminaire;

  model Support "Transverse frame at a candidate pier station"
    input Real kind,width,walkWidth "Street class and half pavement and sidewalk widths";
    input Real hasGrade,fill,level,ground,pavement "Survey flags, profile and surface offset";
    input Real atEnd,fromPrev,toLast "End station flag and distances to other supports";
    output Real halfWidth,keepOut "Half deck width and traffic exclusion radius";
    output Real elevated,selectPier,selectLast;
    output Real cap,solid,offset;
    output Real shaftWidth,shaftDepth,shaftTop;
    output Real beamWidth,beamDepth,beamBase;
    output Real padWidth,padDepth,padBase,padTop,embed;
  protected
    Dimensions section;
  equation
    halfWidth = width+noEvent(if kind>0.5 and kind<2.5 then walkWidth else 0);
    keepOut = halfWidth+1.65;
    elevated = noEvent(if hasGrade>0.5 and fill<0.5 and level-ground>1.3 then 1 else 0);
    selectPier = noEvent(if fromPrev>=25 and toLast>=14 then 1 else 0);
    selectLast = noEvent(if fromPrev>=8 then 1 else 0);
    // The beam penetrates the slab slightly to close sloping seams.
    cap = level+pavement-section.slabDepth+0.09;
    solid = noEvent(if cap-ground<1.4 or (atEnd>0.5 and cap-ground<3.2) then 1 else 0);
    offset = noEvent(if solid>0.5 then 0 else 0.62*halfWidth);
    shaftWidth = noEvent(if solid>0.5 then halfWidth else 0.61);
    shaftDepth = 0.60;
    shaftTop = cap-noEvent(if solid>0.5 then 0.23 else 0.78);
    beamWidth = noEvent(if solid>0.5 then halfWidth else halfWidth-0.3);
    beamDepth = 0.82;
    beamBase = cap-noEvent(if solid>0.5 then 0.24 else 0.67);
    padWidth = 0.95;
    padDepth = 0.76;
    padBase = cap-0.95;
    padTop = cap-0.64;
    embed = 0.35;
    annotation(Documentation(info="<html>
<p>Frame dimensions use horizontal half extents and absolute elevations.
At a low abutment a solid wall replaces the pair of bearing pads and shafts.
Exclusion checks span the full deck over traffic on all levels.</p>
</html>"));
  end Support;
protected
  Real distanceFromCrest,descent;
equation
  gradeLimit = 0.066;
  passes = 6;
  threshold = 0.002;
  distanceFromCrest = max(0,travel-plateau);
  active = noEvent(if distanceFromCrest<=320 then 1 else 0);
  // Integrate a linear slope change over the first 16 metres of each ramp.
  descent = noEvent(if distanceFromCrest<16 then distanceFromCrest^2/32 else distanceFromCrest-8);
  deck = max(current,max(lower,ground)+6.6-gradeLimit*descent);
  limited = max(current,neighbor-gradeLimit*edge);
  annotation(Documentation(info="<html>
<p>Estimates for a visual road mesh. Lengths and absolute elevations are in
metres. The street kinds are motorway (0), main (1), residential (2), alley
(3) and ramp (4). A value of one denotes a set flag. Only stations without
a surveyed profile receive the inferred deck. The road graph supplies
distance along each approach, including routes spanning several features.</p>
</html>"));
end StreetProfile;
