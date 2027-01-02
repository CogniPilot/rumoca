within Rumoca.Rendering;
package EarthOptics "Spectral response and visibility of celestial, surface and vehicle light"
  model Exposure "Catalog availability, aerosol extinction and scintillation phase"
    input Real sunUp,opticalRange,seconds;
    output Real loadStars,haze,phaseSeconds;
  equation
    loadStars = noEvent(if sunUp < 0.095 then 1 else 0);
    haze = min(5,max(0,1800/max(1,opticalRange) - 0.06));
    phaseSeconds = seconds - 120*noEvent(floor(seconds/120));
  end Exposure;

  model StarWindow "The stellar PSF has bounded angular and screen-space support"
    input Real deltaSquared,radiusSquared;
    output Real visible;
  equation
    visible = noEvent(if deltaSquared < 1.44e-4 and radiusSquared <= 85 then 1 else 0);
  end StarWindow;

  model StarResponse "Chromatic gain for the point-spread sample"
    input Real r,g,b,strength,redGain,blueGain;
    output Real red,green,blue;
  equation
    red = strength*r*redGain;
    green = strength*g;
    blue = strength*b*blueGain;
  end StarResponse;

  model StarCell "Cube-face texel containing the candidates for a catalog ray"
    input Real x,y,z;
    output Real address;
  protected
    Real major,axis,front,u,v,col,row;
  equation
    major = max(1e-12,max(abs(x),max(abs(y),abs(z))));
    axis = noEvent(if abs(x)>=major then 0 elseif abs(y)>=major then 1 else 2);
    front = noEvent(if axis<=0 then x elseif axis<=1 then y else z);
    u = noEvent(if axis<=0 then y elseif axis<=1 then z else x);
    v = noEvent(if axis<=0 then z elseif axis<=1 then x else y);
    col = noEvent(floor(min(127,max(0,(u/major+1)*64))));
    row = noEvent(floor(min(127,max(0,(v/major+1)*64))));
    address = ((2*axis+noEvent(if front<0 then 1 else 0))*128+row)*128+col;
    annotation(Documentation(info="<html><p>Each of the six cube faces has 128 by 128 cells. The dominant coordinate selects the face, with ties resolved in X, Y, Z order. The two cyclic successors give the column and row. Clamp the positive edge to the final cell so corner rays stay on that face.</p></html>"));
  end StarCell;

  model StarFrame "Reciprocal pixel basis in the tangent plane of a unit catalog ray"
    input Real x,y,z,dxX,dxY,dxZ,dyX,dyY,dyZ;
    output Real ux,uy,uz,vx,vy,vz;
  protected
    Real a,b,c,det,inverse;
  equation
    a = dyY*z-dyZ*y;
    b = dyZ*x-dyX*z;
    c = dyX*y-dyY*x;
    det = dxX*a+dxY*b+dxZ*c;
    inverse = noEvent(if det>0 then 1 elseif det<0 then -1 else 0)/max(1e-12,abs(det));
    ux = a*inverse;
    uy = b*inverse;
    uz = c*inverse;
    vx = (y*dxZ-z*dxY)*inverse;
    vy = (z*dxX-x*dxZ)*inverse;
    vz = (x*dxY-y*dxX)*inverse;
    annotation(Documentation(info="<html><p>The two ray derivatives need not be orthogonal. Use the dual basis to recover displacements in screen pixels even for oblique or reflected views. A degenerate footprint produces a finite result.</p></html>"));
  end StarFrame;

  model StarFootprint "Screen-space radius and visibility before fetching source photometry"
    input Real x,y,z,ux,uy,uz,vx,vy,vz;
    output Real radiusSquared,visible;
  protected
    Real u,v;
    StarWindow window(deltaSquared=x*x+y*y+z*z,radiusSquared=radiusSquared);
  equation
    u = x*ux+y*uy+z*uz;
    v = x*vx+y*vy+z*vz;
    radiusSquared = u*u+v*v;
    visible = window.visible;
  end StarFootprint;

  model StarRadiance "Atmospheric response for one star or planet on the image sensor"
    input Real radiusSquared,r,g,b,flux,hip,clock_s,elevation,sunUp,altitude,haze;
    output Real red,green,blue;
  protected
    StarPixel pixel(distanceSquared=radiusSquared,flux=flux,hip=hip,clock_s=clock_s,
      elevationSine=elevation,solarSine=sunUp,height_m=altitude,haze=haze);
    StarResponse response(r=r,g=g,b=b,strength=pixel.weight,redGain=pixel.redGain,blueGain=pixel.blueGain);
  equation
    red = response.red;
    green = response.green;
    blue = response.blue;
  end StarRadiance;

  model StarMap "Celestial background, twilight and horizon extinction"
    input Real x,y,z,elevation,sunUp;
    output Real u,v,diffuse,direct,extinction,visible;
  protected
    Real dusk,night,horizon;
  equation
    u = 0.5 - atan2(y,x)/6.283185307179586;
    v = 0.5 - asin(min(1,max(-1,z)))/3.141592653589793;
    dusk = min(1,max(0,(sunUp + 0.28)/0.185));
    night = min(1,max(0,(sunUp - 0.045)/0.05));
    horizon = min(1,max(0,(elevation - 0.002)/0.053));
    diffuse = 0.038*(1 - dusk*dusk*(3 - 2*dusk));
    direct = 1 - night*night*(3 - 2*night);
    extinction = horizon*horizon*(3 - 2*horizon);
    visible = noEvent(if direct <= 0 or elevation <= 0 then 0 else 1);
  end StarMap;

  model StarColor "Night sky response with a diffuse background"
    input Real r,g,b,backgroundR,backgroundG,backgroundB,diffuse,direct,extinction;
    output Real red,green,blue;
  equation
    red = (r*direct/(1 + r*direct) + diffuse*backgroundR)*extinction;
    green = (g*direct/(1 + g*direct) + diffuse*backgroundG)*extinction;
    blue = (b*direct/(1 + b*direct) + diffuse*backgroundB)*extinction;
  end StarColor;

  model PlanetHue "Approximate visible colours, Mercury through Neptune excluding Earth"
    input Real index,flux;
    output Real red,green,blue;
  equation
    red = flux*noEvent(if index < 4.5 then 1 elseif index < 5.5 then 0.60 else 0.42);
    green = flux*noEvent(if index < 0.5 then 0.86 elseif index < 1.5 then 0.98
      elseif index < 2.5 then 0.47 elseif index < 3.5 then 0.86 elseif index < 4.5 then 0.79
      elseif index < 5.5 then 1 else 0.61);
    blue = flux*noEvent(if index < 0.5 then 0.68 elseif index < 1.5 then 0.84
      elseif index < 2.5 then 0.21 elseif index < 3.5 then 0.68 elseif index < 4.5 then 0.47 else 1);
  end PlanetHue;

  model SkyDirection "Unit direction and original length of an east, north, up vector"
    input Real x,y,z;
    output Real east,north,up,magnitude;
  protected
    Real divisor;
  equation
    magnitude = sqrt(x*x + y*y + z*z);
    divisor = max(magnitude,1e-10);
    east = x/divisor;
    north = y/divisor;
    up = z/divisor;
  end SkyDirection;

  model SkyAlignment "Solar and lunar alignment with a unit sky ray"
    input Real east,north,up "Unit viewing direction";
    input Real sunE,sunN,sunUp "Unit solar direction";
    input Real moonE,moonN,moonZ "Lunar direction scaled by its illuminated fraction";
    output Real sunCosine,moonCosine,moonUp,phase;
  protected
    SkyDirection moon(x=moonE,y=moonN,z=moonZ);
  equation
    sunCosine = east*sunE + north*sunN + up*sunUp;
    moonCosine = east*moon.east + north*moon.north + up*moon.up;
    moonUp = moon.up;
    phase = moon.magnitude;
  end SkyAlignment;

  model VeilPoint "Projected wind-driven cirrus coordinates"
    input Real east,north,up,travelX,travelY,cover,moon;
    output Real x,y,z,enabled;
  protected
    Real slope,v;
  equation
    slope = max(0,up) + 0.11;
    v = north/slope - travelY*0.00024;
    x = east/slope - travelX*0.00024 + 0.33*v;
    y = v*5;
    z = 1.2;
    enabled = noEvent(if moon > 0 or (up >= 0.04 and cover > 0) then 1 else 0);
  end VeilPoint;

  model VeilColor "Radiance and transmission of cirrus in front of a sky ray"
    input Real skyR,skyG,skyB,veilR,veilG,veilB,transmission;
    output Real red,green,blue,through;
  equation
    red = skyR*transmission + veilR;
    green = skyG*transmission + veilG;
    blue = skyB*transmission + veilB;
    through = transmission;
  end VeilColor;

  model SkyRadiance "Clear sky, lunar disc and cirrus shared by the dome and its reflection"
    input Real rayUp,sunUp,sunCosine,moonCosine,moonUp,phase,cover;
    input Real lunarSample,broad,medium,small,fine "Supply zeros when VeilPoint disables sampling";
    output Real red,green,blue,through;
  protected
    EarthSky sky(rayUp=rayUp,sunUp=sunUp,sunCosine=sunCosine,moonCosine=moonCosine,moonlit=phase);
    SkyVeil veil(rayUp=rayUp,moonUp=moonUp,moonCosine=moonCosine,phase=phase,day=sky.day,
      lunarSample=lunarSample,high=cover,broad=broad,medium=medium,small=small,fine=fine);
    VeilColor layer(skyR=sky.red,skyG=sky.green,skyB=sky.blue,veilR=veil.red,
      veilG=veil.green,veilB=veil.blue,transmission=veil.through);
  equation
    red = layer.red;
    green = layer.green;
    blue = layer.blue;
    through = layer.through;
  end SkyRadiance;

  model DomeRay "Normalize a dome face direction and measure its chord to the Sun"
    input Real x,y,z "Interpolated direction in east, north, up axes";
    input Real sunE,sunN,sunUp;
    output Real east,north,up,radius;
  protected
    SkyDirection ray(x=x,y=y,z=z);
    Real dx,dy,dz;
  equation
    east = ray.east;
    north = ray.north;
    up = ray.up;
    dx = east - sunE;
    dy = north - sunN;
    dz = up - sunUp;
    radius = sqrt(dx*dx + dy*dy + dz*dz);
  end DomeRay;

  model DomeColor "Sun and point sources seen through the cirrus layer"
    input Real skyR,skyG,skyB,through,nightR,nightG,nightB,sunR,sunG,sunB,gain;
    output Real red,green,blue;
  equation
    red = skyR + through*(nightR + sunR*gain);
    green = skyG + through*(nightG + sunG*gain);
    blue = skyB + through*(nightB + sunB*gain);
  end DomeColor;

  model DomePixel "Filter direct sunlight and stars through cloud and distant ground haze"
    input Real skyR,skyG,skyB,through,nightR,nightG,nightB;
    input Real radius,pixel "Solar chord and its variation across one pixel";
    input Real sunUp,eyeKm(unit="km"),rayUp,visibility(unit="m");
    output Real red,green,blue,alpha;
  protected
    SolarOptics sun(radius=radius,angle=0,axial=0,across=0,eccentricity=0,solarSine=sunUp,
      pixel=pixel,sourceX=0,sourceY=0);
    DomeColor sky(skyR=skyR,skyG=skyG,skyB=skyB,through=through,nightR=nightR,nightG=nightG,
      nightB=nightB,sunR=sun.red,sunG=sun.green,sunB=sun.blue,gain=sun.disc);
    WaterPath air(eyeHeight=0,pointHeight=0,range_m=0,sunUp=sunUp);
    ScenePixel mist(litRed=0,litGreen=0,litBlue=0,glowRed=0,glowGreen=0,glowBlue=0,
      waterPath=0,fill=air.fill,haze=1);
    AerialPerspective ground(eyeHeight_m=eyeKm*1000,rayUp=rayUp,airRange_m=0,visibility_m=visibility);
    AerialColor view(skyR=sky.red,skyG=sky.green,skyB=sky.blue,mistR=mist.red,mistG=mist.green,
      mistB=mist.blue,miss=1,weight=ground.groundWeight,haze=0,weather=0,transmission=1);
  equation
    red = view.red;
    green = view.green;
    blue = view.blue;
    alpha = view.alpha;
  end DomePixel;

  model ReflectionRay "Direction sampled by the cylindrical reflected-sky texture"
    input Real u,v;
    output Real east,north,up,limit_m;
  protected
    OceanDome.DomeDirection ray(u=u,v=v);
  equation
    east = ray.east;
    north = ray.north;
    up = ray.up;
    limit_m = 1e9 "No opaque hit before the cloud deck";
  end ReflectionRay;

  model ReflectionColor "Cloud decks leave a residual transmission for reflected highlights"
    input Real skyR,skyG,skyB,through,deckR,deckG,deckB,opacity;
    output Real red,green,blue,transmission;
  equation
    red = skyR*(1 - opacity) + deckR;
    green = skyG*(1 - opacity) + deckG;
    blue = skyB*(1 - opacity) + deckB;
    transmission = through*(1 - opacity);
  end ReflectionColor;

  constant Real lensClearance(unit="m")=0.12 "Allow for the lens cover at the emitting surface";

  model LampSight "Line of sight and directed emission from a vehicle lamp"
    input Real lampX,lampY,lampZ,eyeX,eyeY,eyeZ "Positions in the same observer frame";
    input Real beamX,beamY,beamZ,cutoff,reach;
    output Real distance_m,axisCos,unitX,unitY,unitZ,directed;
  protected
    Real dx,dy,dz;
  equation
    dx=lampX-eyeX;
    dy=lampY-eyeY;
    dz=lampZ-eyeZ;
    distance_m=max(0.01,sqrt(dx*dx+dy*dy+dz*dz));
    unitX=dx/distance_m;
    unitY=dy/distance_m;
    unitZ=dz/distance_m;
    axisCos=-(beamX*unitX+beamY*unitY+beamZ*unitZ);
    directed=noEvent(if cutoff>0 and axisCos>cutoff and distance_m<=reach then 1 else 0);
  end LampSight;

  model GlareGate "Reject hidden lamps and rays outside the lens before sampling the halo"
    input Real lampX,lampY,lampZ,eyeX,eyeY,eyeZ,beamX,beamY,beamZ,cutoff,reach;
    input Real rayX,rayY,rayZ,limit;
    output Real enabled,distance_m,axisCos,deltaX,deltaY,deltaZ;
  protected
    LampSight sight(lampX=lampX,lampY=lampY,lampZ=lampZ,eyeX=eyeX,eyeY=eyeY,eyeZ=eyeZ,
      beamX=beamX,beamY=beamY,beamZ=beamZ,cutoff=cutoff,reach=reach);
    Real alignment;
  equation
    distance_m=sight.distance_m;
    axisCos=sight.axisCos;
    alignment=rayX*sight.unitX+rayY*sight.unitY+rayZ*sight.unitZ;
    enabled=noEvent(if distance_m>limit+lensClearance or alignment<0.92 then 0 else sight.directed);
    deltaX=rayX-sight.unitX;
    deltaY=rayY-sight.unitY;
    deltaZ=rayZ-sight.unitZ;
  end GlareGate;

  model LampColor "Normalize the glare without clipping saturated channels independently"
    input Real r,g,b,strength;
    output Real red,green,blue;
  protected
    Real gain;
  equation
    gain = strength/max(1,max(r,max(g,b)));
    red = r*gain;
    green = g*gain;
    blue = b*gain;
  end LampColor;

  model VolumeRay "Lighting and midpoint altitude along a local-space volume interval"
    input Real mu,eyeUp,rayUp,entry,exitDistance,scale;
    output Real lobe,height;
  equation
    lobe = max(0,mu)^12;
    height = (eyeUp + rayUp*0.5*(entry + exitDistance)/max(1e-12,scale))/1000;
  end VolumeRay;

  model FlowTap "Evaluate the centre of a subsegment in the emitter frame"
    input Real entry,width,index,eyeX,eyeY,eyeZ;
    input Real rayX,rayY,rayZ,floorY;
    output Real sampleX,sampleY,sampleZ,aboveFloor,axial,radial;
  protected
    Real distance;
  equation
    distance = entry + (index + 0.5)*width;
    sampleX = eyeX + rayX*distance;
    sampleY = eyeY + rayY*distance;
    sampleZ = eyeZ + rayZ*distance;
    aboveFloor = sampleY - floorY;
    axial = 0.5 - eyeX;
    radial = sqrt(eyeY*eyeY + eyeZ*eyeZ);
  end FlowTap;

  model LightFootprint "Subpixel lamp visibility and radius in the depth buffer"
    input Real px,py,quarterX,quarterY,diameter,rangeM,hitM;
    output Real radial,enabled;
  protected
    Real x,y;
  equation
    x = (px*4 - quarterX)/max(1,diameter);
    y = (py*4 - quarterY)/max(1,diameter);
    radial = x*x + y*y;
    enabled = noEvent(if rangeM > hitM + max(0.035,hitM*0.00015) or radial >= 1 then 0 else 1);
  end LightFootprint;

  model LampRadiance "Decode the intensity channels of a packed ground-light sample"
    input Real r,g,b,weight;
    output Real red,green,blue;
  equation
    red = r*r*weight/131072;
    green = g*g*weight/131072;
    blue = b*b*weight/131072;
  end LampRadiance;

  model LensPoint "Coordinates along and across the displaced solar image"
    input Real px,py,width,height,pitch,sourceX,sourceY;
    output Real angle,along,across,eccentricity;
  protected
    Real x,y,denominator;
  equation
    x = (px - 0.5*width)*pitch;
    y = (0.5*height - py)*pitch;
    angle = atan2(y - sourceY,x - sourceX + 1e-7);
    eccentricity = sqrt(sourceX*sourceX + sourceY*sourceY);
    denominator = max(1e-7,eccentricity);
    along = (sourceX*x + sourceY*y)/denominator;
    across = (sourceX*y - sourceY*x)/denominator;
  end LensPoint;

  model SightLine "A negative hit depth indicates a clear sky ray"
    input Real hitM,lowCover,midCover;
    output Real rangeM,miss,clouds,receiver;
  equation
    miss = noEvent(if hitM < 0 then 1 else 0);
    rangeM = noEvent(if hitM < 0 then 50000 else hitM);
    clouds = noEvent(if lowCover > 0 or midCover > 0 then 1 else 0);
    receiver = noEvent(if clouds > 0 and hitM >= 0 and hitM < 48000 then 1 else 0);
  end SightLine;

  model AerialColor "Atmospheric fill over the sky or a partially obscured surface"
    input Real skyR,skyG,skyB,mistR,mistG,mistB,miss,weight,haze,weather,transmission;
    output Real red,green,blue,alpha;
  protected
    Real fill,sky;
  equation
    fill = noEvent(if miss > 0 then weight else max(haze,weather));
    sky = noEvent(if miss > 0 then 1 - weight else 0);
    red = skyR*sky + mistR*fill;
    green = skyG*sky + mistG*fill;
    blue = skyB*sky + mistB*fill;
    alpha = noEvent(if miss > 0 then 1 else 1 - (1 - fill)*transmission);
  end AerialColor;

  model Glow "Composite subpixel emitters over the atmospheric fill"
    input Real r,g,b,a,lampR,lampG,lampB;
    output Real red,green,blue,alpha;
  protected
    Real coverage;
  equation
    coverage = min(1,max(0,max(lampR,max(lampG,lampB))));
    red = lampR + (1 - coverage)*r;
    green = lampG + (1 - coverage)*g;
    blue = lampB + (1 - coverage)*b;
    alpha = coverage + (1 - coverage)*a;
  end Glow;
  annotation(Documentation(info="<html>
<p><code>Exposure</code> enables the stellar catalog when the vertical solar direction
component falls below 0.095. The scintillation phase repeats after 120 s. Vary optical range
separately to inspect haze.</p>
</html>"));
end EarthOptics;
