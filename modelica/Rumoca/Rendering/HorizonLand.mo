// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model HorizonLand "Synthetic Midwestern fields and neighbourhoods beyond a measured survey"
  input Real east,south,distance "Local metres and distance beyond the surveyed square";
  input Real edgeR,edgeG,edgeB "Survey collar, in sRGB bytes";
  input Real settlement "Regional density prior, zero to one";
  output Real red,green,blue "Display-encoded RGB bytes";
  function regionalHeight "Join a detailed survey to a coarser regional triangulation"
    input Real distance,localHeight,remoteHeight,radius;
    output Real height;
  protected
    Real t;
  algorithm
    t := min(1,max(0,distance/radius));
    height := localHeight + t*t*(3-2*t)*(remoteHeight-localHeight);
  end regionalHeight;

  model SurveyJoin "Share the contact surface with the exported regional mesh"
    input Real gap,localHeight,remoteHeight;
    output Real height,radius;
  equation
    radius = 128;
    height = regionalHeight(gap,localHeight,remoteHeight,radius);
  end SurveyJoin;

  model Corridor "One owner for each exterior parcel in a local approach survey"
    input Real east,north,halfSurvey;
    output Real includeParcel,column,row,districtEast,districtNorth;
  equation
    includeParcel = noEvent(if max(abs(east),abs(north))>halfSurvey then 1 else 0);
    column = noEvent(floor(east/300));
    row = noEvent(floor(-north/300));
    districtEast = noEvent(floor(east/140));
    districtNorth = noEvent(floor(north/140));
  end Corridor;

  model OpticalCanopy "Estimate individual crowns from a 9 metre orthophoto patch"
    input Real green,bias,excess,spread,contrast,coreLight,coreGreen "sRGB byte statistics";
    input Real draw,form,age "Independent, stable unit samples per ground cell";
    output Real pitch,jitter,confidence,plant,radius,height;
  protected
    Real a,b,c,d,e,score,density;
  equation
    pitch = 9;
    jitter = 0.68;
    a = max(0,5.500320-0.037321*green-0.011316*bias+0.105492*excess
      +0.035055*spread-0.106738*contrast-0.013375*coreLight+0.003336*coreGreen);
    b = max(0,-1.772134+0.017430*green+0.084404*bias+0.074989*excess
      +0.011467*spread+0.146590*contrast-0.021822*coreLight-0.015316*coreGreen);
    c = max(0,-0.318921-0.001572*green+0.283002*bias-0.032533*excess
      +0.003834*spread+0.077125*contrast+0.015477*coreLight-0.116491*coreGreen);
    d = max(0,0.651406-0.024899*green+0.189544*bias+0.154180*excess
      +0.030651*spread-0.071174*contrast+0.008516*coreLight+0.018538*coreGreen);
    e = max(0,0.675521-0.012585*green-0.030584*bias-0.024198*excess
      +0.051192*spread-0.282237*contrast+0.021553*coreLight+0.036046*coreGreen);
    score = 0.524042+1.840753*a+1.604141*b-1.713238*c-1.587146*d-2.515298*e;
    confidence = 1/(1+exp(-score));
    density = max(0,1.8*(confidence-0.68))*min(1,max(0,(contrast-3)/6));
    plant = noEvent(if draw<density then 1 else 0);
    height = (7+11*age)*(0.7+0.3*confidence);
    radius = min(5.4,height*(0.21+0.115*form));
    annotation(Documentation(info="<html>
<p>Five rectified units fitted to Indiana GIO 2018 imagery. Positive examples
were 3,157 OpenStreetMap trees and 1,600 woodland points. The negative
set sampled 800 points each on fields, parking areas, water, buildings,
roads and aeroways from the December 24, 2026 Indiana extract. The
standardisation of each input is folded into the first layer. Crown sizes
are procedural estimates. No height or LiDAR data enters the classifier.</p>
</html>"));
  end OpticalCanopy;

  model Ring "Concentrate the available texture and triangle budget near the seam"
    input Real fraction "Normalised radial coordinate";
    output Real distance,collar;
  equation
    distance = 150*(exp(fraction*log(121))-1);
    collar = min(distance,140);
  end Ring;
  model Relief "Fade measured terrain into low rolling ground and Earth curvature"
    input Real east,south,distance,edgeHeight,meanHeight,normalX,normalY,normalZ;
    output Real elevation,nx,ny,nz;
  protected
    Real a,b,c,fade,weight,dx,dy,dz,magnitude;
  equation
    a = 0.0022*east+0.0016*south;
    b = 0.0045*south-0.0027*east;
    c = 0.007*east+0.009*south;
    fade = exp(-distance/230);
    weight = 1-fade*(1+distance/230);
    elevation = edgeHeight+weight*(meanHeight-edgeHeight+12*sin(a)+5*sin(b)+2.5*sin(c)
      -(east^2+south^2)/12742000);
    dx = fade*normalX - (1-fade)*(0.0264*cos(a)-0.0135*cos(b)+0.0175*cos(c));
    dz = fade*normalZ - (1-fade)*(0.0192*cos(a)+0.0225*cos(b)+0.0225*cos(c));
    dy = fade*normalY+1-fade;
    magnitude = max(0.001,sqrt(dx*dx+dy*dy+dz*dz));
    nx = dx/magnitude;
    ny = dy/magnitude;
    nz = dz/magnitude;
  end Relief;
protected
  Real u,v,px,py,key,parcel,tract,roofKey,roof,tree,lanes,fieldBound;
  Real pathX,pathY,grain,woods,town,shrub,shade,landR,landG,landB,blend;
equation
  u = 0.9995*east + 0.031*south;
  v = 0.9995*south - 0.031*east;
  px = noEvent(floor(u/408));
  py = noEvent(floor(v/324));
  key = 1217.3*sin(px*12.79+py*31.31);
  parcel = key-noEvent(floor(key));
  tract = sin(0.0031*u+0.002*v)+0.68*sin(0.0045*v-0.0009*u)+0.27*sin(0.013*u+0.011*v);
  pathX = abs(u-102*noEvent(floor(u/102+0.5)));
  pathY = abs(v-108*noEvent(floor(v/108+0.5)));
  lanes = min(1,max(0,1.75-min(pathX,pathY)/3.8));
  fieldBound = max(abs(u-408*px-204)-196,abs(v-324*py-162)-154);
  roofKey = 1311.23*sin(noEvent(floor(u/17))*23.53+noEvent(floor(v/18))*61.94);
  roof = noEvent(if min(pathX,pathY) < 8 or min(pathX,pathY) > 28 then 0 else
    (if abs(sin(u*0.1848)) > 0.52 and abs(sin(v*0.17453)) > 0.52 then
      27+56*(roofKey-floor(roofKey)) else 0));
  grain = 9*sin(u*1.43+v*0.53)*sin(v*1.17-u*0.42)+6*sin(east*0.40+sin(south*1.8));
  woods = sin(0.021*u+sin(0.031*v))+sin(0.017*v+0.6*sin(0.024*u))+0.25*sin(0.066*u+0.044*v);
  shrub = min(1,max(0,1.05-0.14*abs(fieldBound)));
  tree = min(1,max(0,2.1*(woods-1.02)+0.034*grain+0.60*tract)+0.72*shrub);
  town = min(1,max(0,1.45+1.8*settlement-distance/2350+0.78*tract+0.5*(parcel-0.5)));
  shade = grain+4*sin(u*0.8+v*0.21);
  landR = (1-town)*(106+44*parcel)+town*(104+roof+26*lanes);
  landG = (1-town)*(123+9*parcel)+town*(119+0.79*roof+13*lanes);
  landB = (1-town)*(64+28*parcel)+town*(87+0.99*roof+34*lanes);
  blend = min(1,distance/140);
  red = edgeR+blend*((1-tree)*landR+tree*59+shade-edgeR);
  green = edgeG+blend*((1-tree)*landG+tree*82+shade-edgeG);
  blue = edgeB+blend*((1-tree)*landB+tree*55+shade-edgeB);
  annotation(Documentation(info="<html>
<p>The outer ground is visual context. Only the inner seam follows measured
terrain. All fields, streets and tree cover outside it are synthetic.</p>
</html>"));
end HorizonLand;
