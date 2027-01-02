// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package RoadSurvey "Inferred cross-sections and elevation profiles for mapped streets"
  model District "Assign a whole street triangle to one streaming cell by its centroid"
    input Real ax,az,bx,bz,cx,cz "Vertices in scene east and south metres";
    output Real column,row;
  protected
    constant Real pitch=640 "Metres between cell centres";
  equation
    column=noEvent(floor((ax+bx+cx)/(3*pitch)+0.5));
    row=noEvent(floor((az+bz+cz)/(3*pitch)+0.5));
  end District;

  model Section "Lane count and edge-to-edge pavement from the survey tags"
    input Real kind "0 motorway, 1 major, 2 local, 3 service, 4 link";
    input Real oneway,mappedLanes,mappedWidth "Missing measurements enter as zero";
    output Real lanes,halfWidth;
  protected
    Real laneWidth,shoulder;
  equation
    lanes = noEvent(if mappedLanes>0 then mappedLanes elseif (oneway>0.5 and kind>1.5)
               or (kind>2.5 and kind<3.5) then 1 else 2);
    laneWidth = noEvent(if kind<0.5 then 3.65 elseif kind>1.5 and kind<2.5 then 3.05 else 3.4);
    shoulder = noEvent(if kind<0.5 then 1.65 elseif kind>2.5 then 0.55
               elseif kind>1.5 then 1.25 elseif oneway>0.5 then 0.45 else 0.7);
    halfWidth = noEvent(if mappedWidth>0 then mappedWidth/2 else shoulder+lanes*laneWidth/2);
  end Section;

  model Walk "Resolve mapped sidewalks and the role of each carriageway at crossings"
    input Real kind,oneway,ring,leg "Leg joins a circulating carriageway";
    input Real leftTag,rightTag "Positive for a sidewalk, negative for none or separately mapped";
    output Real leftWalk,rightWalk,infer,allowMapped;
  protected
    Real urban,ordinary;
  equation
    urban=noEvent(if kind>0.5 and kind<2.5 then 1 else 0);
    ordinary=noEvent(if ring>0 or leg>0 then 0 else urban);
    // Separate walks and split approaches are drawn from their own path axes.
    leftWalk=noEvent(if ring>0 or leftTag<0 then 0 elseif leftTag>0 then 1 else ordinary);
    rightWalk=noEvent(if ring>0 or rightTag<0 then 0 elseif rightTag>0 then 1 else ordinary);
    infer=noEvent(if oneway>0 then 0 else min(ordinary,min(leftWalk,rightWalk)));
    allowMapped=noEvent(if ring>0 then 0 else urban);
  end Walk;

  model Crosswalk "Cross a path at its mapped station or estimate a setback on a two-way street"
    input Real mapped,cosine,width,crossWidth "Widths are pavement half widths";
    output Real setback,halfLength,accepted;
  protected
    Real sine;
  equation
    sine=sqrt(max(0,1-cosine^2));
    accepted=noEvent(if mapped>0 then (if sine>=0.6 then 1 else 0)
                     elseif abs(cosine)<0.64 then 1 else 0);
    halfLength=1.2;
    // The near corner of the crossing must clear the entire cross street.
    setback=(crossWidth+abs(cosine)*width)/max(0.1,sine)+3.2;
  end Crosswalk;

  model Path "Pedestrian, shared and cycle paths beneath carriageways and crossing paint"
    input Real kind "0 footway, 1 cycleway, 2 plaza, 3 trail, 4 steps";
    input Real mappedWidth,oneway,surface,pavement;
    output Real halfWidth,lift,asphalt,red,green,blue;
  protected
    Real estimate,earth;
  equation
    estimate=noEvent(if kind<0.5 then 1.85 elseif kind<1.5 then
      (if oneway>0 then 1.75 else 3.2) elseif kind<2.5 then 4.8 elseif kind<3.5 then 1.4 else 1.7);
    halfWidth=0.5*noEvent(if mappedWidth>0 then min(12,max(0.45,mappedWidth)) else estimate);
    // Surface codes: unknown, generic pavement, asphalt, stone, earth.
    earth=noEvent(if surface>3.5 or (surface<0.5 and kind>2.5 and kind<3.5) then 1 else 0);
    asphalt=noEvent(if (surface>1.5 and surface<2.5) or
      (kind>0.5 and kind<1.5 and surface<1.5) then 1 else 0);
    lift=pavement*noEvent(if earth>0 then .32 elseif asphalt>0 then .74 else .54);
    red=noEvent(if earth>0 then .235 elseif asphalt>0 then .123 else .30);
    green=noEvent(if earth>0 then .174 elseif asphalt>0 then .129 else .286);
    blue=noEvent(if earth>0 then .116 elseif asphalt>0 then .133 else .26);
  end Path;

  model Steps "Outdoor flight fitted to the underlying landscape"
    input Real length,total,rise,halfWidth,stepCount,grade,handrails;
    output Real treads,left,right,height,gauge,posts,edge;
  protected
    Real observed,estimated,budget;
  equation
    // A coarse DEM misses short risers. Use longer terraces when relief is
    // small, without raising the upper landing away from its connecting path.
    observed = abs(rise);
    estimated = noEvent(if stepCount>0 then floor(stepCount*length/max(0.01,total)+0.5)
      else max(floor(length/1.65+0.5),ceil(max(observed,abs(grade)*length)/0.16)));
    budget = noEvent(max(1,min(256,floor(length/0.20))));
    treads = noEvent(if length<0.45 or length>100 then 0 else min(budget,max(2,estimated)));
    // 0 unspecified, 1 both, 2 left, 3 right, 4 neither.
    left = noEvent(if (handrails>=0.5 and handrails<2.5) or (handrails<0.5 and halfWidth>=0.52) then 1 else 0);
    right = noEvent(if (handrails>=0.5 and handrails<1.5) or (handrails>=2.5 and handrails<3.5)
      or (handrails<0.5 and halfWidth>=0.78) then 1 else 0);
    height = 0.94;
    gauge = min(0.052,halfWidth/12);
    posts = noEvent(max(1,ceil(length/1.65)));
    edge = min(0.064,length/max(1,treads)*0.18);
  end Steps;

  model Tread "Keep level treads above both terrain edges with a buried base"
    input Real low,high,lift,grade,fraction;
    output Real top,bottom;
  equation
    top = high+lift+0.018+noEvent(if grade>0 then 0.035*fraction
       elseif grade<0 then 0.035*(1-fraction) else 0);
    bottom = low-0.08;
  end Tread;

  model PedestrianRing "Quality of a closed subpath around a pedestrian island"
    input Real count,perimeter,twiceArea,nearest,farthest;
    output Real radius;
  protected
    Real size,roundness;
  equation
    size=sqrt(abs(twiceArea)/6.283185307179586);
    roundness=6.283185307179586*abs(twiceArea)/max(0.01,perimeter^2);
    radius=noEvent(if count>=8 and size>=5 and size<=35 and nearest>0.71*farthest
      and roundness>=0.88 then size else 0);
  end PedestrianRing;

  model Plaza "Concentric connected paths around an open centre, or a mapped fountain"
    input Real innerRadius,outerRadius,separation,linked,clearance,mapped,pavement;
    output Real deck,basin,lip,jet,lift;
  protected
    Real ratio,fit;
  equation
    ratio=outerRadius/max(0.1,innerRadius);
    fit=noEvent(if linked>0 and separation<0.22*innerRadius and ratio>1.28 and ratio<2.55
      and clearance>=outerRadius then 1 else 0);
    deck=noEvent(if fit>0 then min(clearance,outerRadius+1.45) else 0);
    basin=noEvent(if mapped>0 then min(mapped,12) elseif fit>0 then min(5,0.43*innerRadius) else 0);
    lip=min(0.62,0.25+0.08*basin);
    jet=min(2.6,0.65*basin);
    lift=0.87*pavement;
  end Plaza;

  model SportsCourt "Fit court dimensions to measured outlines or pedestrian setbacks"
    input Real sport "1 soccer, 2 tennis, 3 basketball, 4 American football, 5 skating";
    input Real span,width,margin,endMargin,pavement;
    output Real length,breadth,corner,lift,stripe,red,green,blue;
  protected
    Real rink,field;
  equation
    rink=noEvent(if sport>4.5 then 1 else 0);
    field=noEvent(if sport<1.5 or (sport>3.5 and sport<4.5) then 1 else 0);
    breadth=noEvent(if width>0 then width elseif rink>0 then min(20,max(0,2*margin-3)) else 0);
    length=noEvent(if span>0 then span else min(2.05*breadth,max(0,2*endMargin-3)));
    corner=noEvent(if rink>0 then min(breadth,length)*0.28 else 0);
    lift=0.86*pavement;
    stripe=min(0.15,max(0.06,breadth*0.005));
    red=noEvent(if field>0 then 0.066 elseif rink>0 then 0.5 elseif sport<2.5 then 0.07 else 0.41);
    green=noEvent(if field>0 then 0.233 elseif rink>0 then 0.49 elseif sport<2.5 then 0.213 else 0.176);
    blue=noEvent(if field>0 then 0.079 elseif rink>0 then 0.44 elseif sport<2.5 then 0.29 else 0.095);
  end SportsCourt;

  model Crown "Fixed ReLU basis and synthetic labels for estimating bridge camber"
    input Real span "Distance between abutments in metres";
    input Real draw "Synthetic vertical curvature sample, zero to one";
    output Real h1,h2,h3,h4,h5,target;
  protected
    Real size,radius;
  equation
    size = min(6,max(0,span/100));
    h1 = size;
    h2 = max(0,size-1);
    h3 = max(0,size-2);
    h4 = max(0,size-3);
    h5 = max(0,size-4);
    // Height above the chord at the midpoint of a circular vertical curve.
    radius = 3000+3000*draw;
    target = radius-sqrt(radius^2-(50*size)^2);
  end Crown;

  model Approach "Estimate a missing abutment from the continuing street grade"
    input Real height,neighbor,travel,gradeLimit;
    output Real abutment,search;
  equation
    search = 100;
    abutment = max(height,neighbor-0.5*gradeLimit*travel);
  end Approach;

  model Cut "Constrain the ground triangles below the deck through each abutment"
    input Real along,across "Distance from the span midpoint in the road frame";
    input Real run,width,step "Span length, pavement half-width and terrain spacing";
    input Real first,last,terrain;
    output Real reach,level;
  protected
    Real beyond,margin,cap;
  equation
    // Include the far vertices of the two triangles touched by each edge.
    margin = sqrt(2)*step;
    reach = width+margin+run/2;
    beyond = max(0,abs(along)-run/2);
    cap = (first+last)/2+(last-first)*along/max(0.01,run);
    level = noEvent(if beyond^2+max(0,abs(across)-width)^2<=margin^2
                then min(terrain,cap) else terrain);
  end Cut;

  model SupportPlane "Finite bridge slab with mitre overlap and flush transitions to bare earth"
    input Real run,first,last,firstGround,lastGround,firstMiter,lastMiter,halfWidth,lift,depth;
    output Real along,top,extent,slope,thickness,raised;
  protected
    Real start,finish,beforeLength,afterLength,gap;
  equation
    start = first+min(lift,max(0,first-firstGround));
    finish = last+min(lift,max(0,last-lastGround));
    slope = (finish-start)/max(0.01,run);
    beforeLength = halfWidth*abs(firstMiter)+0.002;
    afterLength = halfWidth*abs(lastMiter)+0.002;
    extent = (run+beforeLength+afterLength)/2;
    along = extent-beforeLength;
    top = start+along*slope;
    gap = (first-firstGround+last-lastGround)/2;
    raised = noEvent(if gap>depth then 1 else 0);
    thickness = depth;
  end SupportPlane;

  model Rail "Drop only the parapet that intersects a merging carriageway at deck height"
    input Real gap,halfWidth,heightDifference,railWidth;
    output Real conflict;
  equation
    conflict = noEvent(if abs(heightDifference)<2.5 and gap<=halfWidth+railWidth then 1 else 0);
  end Rail;

  model MappedDeck "Estimate clearance on a mapped bridge between terrain contacts"
    input Real span,station,first,last,current,layer;
    output Real level;
  protected
    Real t,crown,clearance,baseline;
  equation
    t = min(1,max(0,station/max(0.01,span)));
    crown = 4*t*(1-t);
    baseline = first+(last-first)*t;
    clearance = min(5.8*max(1,min(3,layer)),0.045*span);
    level = max(baseline+min(1.4,span*0.008)*crown,current+clearance*crown);
  end MappedDeck;

  model Deck "Smooth crest, exact endpoint interpolation and a bounded longitudinal grade"
    input Real span,station,first,last,gradeLimit,current;
    input Real w1,w2,w3,w4,w5 "Learned readout of the synthetic camber estimator";
    output Real level;
  protected
    Crown hidden(span=span,draw=0.5);
    Real t,camber,rise;
  equation
    t = min(1,max(0,station/max(0.01,span)));
    camber = w1*hidden.h1+w2*hidden.h2+w3*hidden.h3+w4*hidden.h4+w5*hidden.h5;
    rise = max(0,min(camber,(gradeLimit*span-abs(first-last))/4));
    level = max(current,(1-t)*first+t*last+4*t*(1-t)*rise);
  end Deck;
  annotation(Documentation(info="<html>
<p><code>District</code> uses the centroid of each street triangle to select one cell on a 640
m grid. A triangle crossing a cell boundary stays intact, so load it with its assigned
cell.</p>
</html>"));
end RoadSurvey;
