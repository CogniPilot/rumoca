within Rumoca.Rendering;
package ViewSample "Coordinate, visibility and radiance equations for primary view samples"
  model ScreenPoint "Upper-left pixel coordinates to clip coordinates"
    input Real px,py,width,height;
    output Real clipX,clipY;
  equation
    clipX = 2*px/width - 1;
    clipY = 1 - 2*py/height;
    annotation(Documentation(info="<html>
<p>Supply positive image dimensions. The corner <code>{0,0}</code> maps to <code>{-1,1}</code>
in clip coordinates. To sample the centre of the first pixel, pass <code>{0.5,0.5}</code>.</p>
</html>"));
  end ScreenPoint;

  model PrimaryRay "Unit direction from the eye to a sample in the same frame"
    input Real x,y,z,eyeX,eyeY,eyeZ;
    output Real rayX,rayY,rayZ,forwardCosine "The camera frame looks along negative Z";
    Real rangeM;
  protected
    Real dx,dy,dz,inverse;
  equation
    dx = x-eyeX;
    dy = y-eyeY;
    dz = z-eyeZ;
    rangeM = sqrt(dx*dx+dy*dy+dz*dz);
    inverse = 1/max(1e-12,rangeM);
    rayX = dx*inverse;
    rayY = dy*inverse;
    rayZ = dz*inverse;
    forwardCosine = -rayZ;
    annotation(Documentation(info="<html>
<p>The direction is the sample position minus the eye position divided by the range in metres.
At coincident positions the result is zero. Check the range before relying on a unit
direction.</p>
</html>"));
  end PrimaryRay;

  model ViewportPixel "Map a physical pixel in a subviewport to upper-left Earth frame pixels"
    input Real x,y,left,top,width,height,frameWidth,frameHeight;
    output Real px,py,localX,localY,u,v,clipX,clipY;
  protected
    ScreenPoint screen(px=localX,py=localY,width=width,height=height);
  equation
    localX = x-left;
    localY = y-top;
    px = localX*frameWidth/width;
    py = localY*frameHeight/height;
    u = localX/width;
    v = localY/height;
    clipX = screen.clipX;
    clipY = screen.clipY;
  end ViewportPixel;

  model RayLimit "Measure a reversed depth sample along its ray. Clear depth means sky"
    input Real depth,forwardM,forwardCosine;
    output Real rangeM,covered;
  equation
    covered = noEvent(if depth>0 then 1 else 0);
    rangeM = noEvent(if covered>0 then forwardM/forwardCosine else -1);
  end RayLimit;

  model ProjectedDepth "Recover forward distance from the Z and W rows of a reversed clip transform"
    input Real depth,clipZZ,clipZW,clipWZ,clipWW,viewRayZ,submerged;
    output Real rangeM,water,occluded;
  protected
    Real d,forwardM;
    RayLimit limit(depth=depth,forwardM=forwardM,forwardCosine=max(0.001,-viewRayZ));
  equation
    d = max(1e-9,depth);
    forwardM = (clipWZ-d*clipWW)/(clipZZ-d*clipZW);
    rangeM = limit.rangeM;
    water = noEvent(if submerged>0.5 then 1 else 0);
    occluded = water*limit.covered;
  end ProjectedDepth;

  model DepthRange "Ray length from reversed perspective depth. Clear depth means sky"
    input Real depth,nearM,farM,forwardCosine;
    output Real rangeM;
  protected
    Real forwardM;
    RayLimit limit(depth=depth,forwardM=forwardM,forwardCosine=max(1e-6,forwardCosine));
  equation
    forwardM = nearM/(depth + (1 - depth)*nearM/farM);
    rangeM = limit.rangeM;
  end DepthRange;

  model SurfaceDistance "Resolve opaque depth for clipping a translucent volume"
    input Real depth,projectionZ,projectionW,logScale;
    output Real distance_m;
  protected
    Real perspective,logarithmic;
  equation
    perspective = projectionW/min(-1e-15,2*depth-1+projectionZ);
    logarithmic = exp(2*log(2)*depth/noEvent(if logScale>0 then logScale else 1))-1;
    distance_m = noEvent(if depth>=1 then 1e10 else if logScale>0 then logarithmic else perspective);
  end SurfaceDistance;

  model VolumeDepth "Project the selected volume sample to the attached depth buffer"
    input Real eyeDepth,clipZ,clipW,logScale;
    output Real depth;
  protected
    Real perspective,logarithmic;
  equation
    perspective = 0.5+0.5*clipZ/max(1e-15,clipW);
    logarithmic = log(1+max(0,eyeDepth))*logScale/(2*log(2));
    depth = noEvent(if eyeDepth<=0 then 0 elseif logScale>0 then logarithmic else perspective);
    annotation(Documentation(info="<html><p>Use the inverse of the opaque-surface depth mapping for translucent volumes. A clipped layer writes the near plane because the opaque image already limited its optical path.</p></html>"));
  end VolumeDepth;

  model LayerColor "Atmosphere output for straight linear and premultiplied display targets"
    input Real r,g,b,opacity,encoded;
    output Real red,green,blue,alpha;
  protected
    Real inverse;
    Real lr,lg,lb;
  equation
    inverse = 1/max(1e-6,opacity);
    lr = r*inverse;
    lg = g*inverse;
    lb = b*inverse;
    red = noEvent(if encoded > 0 then max(0,lr)^(1/2.2)*opacity else lr);
    green = noEvent(if encoded > 0 then max(0,lg)^(1/2.2)*opacity else lg);
    blue = noEvent(if encoded > 0 then max(0,lb)^(1/2.2)*opacity else lb);
    alpha = opacity;
  end LayerColor;

  model LinearColor "Scene-linear radiance from display values"
    input Real r,g,b;
    output Real red,green,blue;
  equation
    red=max(0,r)^2.2;
    green=max(0,g)^2.2;
    blue=max(0,b)^2.2;
  end LinearColor;

  model WindowLight "Schlick reflection of the sky from clear material"
    input Real cosine,r,g,b,opacity,skyR,skyG,skyB;
    output Real red,green,blue,alpha;
  protected
    Real reflectance;
  equation
    reflectance=0.04+0.96*(1-min(1,max(0,cosine)))^5;
    red=r+reflectance*(skyR-r);
    green=g+reflectance*(skyG-g);
    blue=b+reflectance*(skyB-b);
    alpha=opacity+reflectance*(1-opacity);
  end WindowLight;

  model SurfaceLight "Direct, lunar and local light with emissive surfaces"
    input Real r,g,b,emission,sunUp,moon,lampR,lampG,lampB;
    output Real red,green,blue;
  protected
    Real phase,day,night,gain;
  equation
    phase=min(1,max(0,(sunUp+0.13)/0.24));
    day=phase*phase*(3-2*phase);
    night=(1-day)*(0.22+0.78*moon);
    gain=1-min(1,max(0,emission));
    red=r*(1+gain*(0.006*night+day+lampR-1));
    green=g*(1+gain*(0.009*night+day+lampG-1));
    blue=b*(1+gain*(0.014*night+day+lampB-1));
  end SurfaceLight;

  model RayCamera "World ray and stopping criteria for a layered local scene"
    input Real x,y,z;
    output Real rayX,rayY,rayZ,farM,layers,opaque,minThrough;
  protected
    PrimaryRay ray(x=x,y=y,z=z,eyeX=0,eyeY=0,eyeZ=0);
  equation
    rayX=ray.rayX;
    rayY=ray.rayY;
    rayZ=ray.rayZ;
    farM=22000;
    layers=8;
    opaque=0.996;
    minThrough=0.01;
  end RayCamera;

  model RayContact "Orient the hit face and spawn the shadow and reflection rays"
    input Real ox,oy,oz,dx,dy,dz,distanceM,travelM,nx,ny,nz,sunX,sunY,sunZ;
    output Real x,y,z,normalX,normalY,normalZ,shadowX,shadowY,shadowZ,shadowLimit;
    output Real cosine,reflectX,reflectY,reflectZ,rangeM;
  protected
    RasterMaterial.FaceOrientation face(rasterFront=noEvent(if nx*dx+ny*dy+nz*dz>0 then 0 else 1),
      winding=1,side=0,nx=nx,ny=ny,nz=nz,x=x,y=y,z=z,bias=max(0.001,distanceM*0.00002));
  equation
    x=ox+distanceM*dx;
    y=oy+distanceM*dy;
    z=oz+distanceM*dz;
    normalX=face.normalX;
    normalY=face.normalY;
    normalZ=face.normalZ;
    shadowX=face.shadowX;
    shadowY=face.shadowY;
    shadowZ=face.shadowZ;
    shadowLimit=noEvent(if normalX*sunX+normalY*sunY+normalZ*sunZ>0 then 600 else 0);
    cosine=-(normalX*dx+normalY*dy+normalZ*dz);
    reflectX=dx+2*cosine*normalX;
    reflectY=dy+2*cosine*normalY;
    reflectZ=dz+2*cosine*normalZ;
    rangeM=travelM+distanceM;
  end RayContact;

  model RayAdvance "Continue beyond a transparent layer while preserving camera distance"
    input Real ox,oy,oz,dx,dy,dz,distanceM,travelM;
    output Real nextX,nextY,nextZ,nextM;
  protected
    Real advance;
  equation
    advance=distanceM+max(0.0005,distanceM*1e-6);
    nextX=ox+advance*dx;
    nextY=oy+advance*dy;
    nextZ=oz+advance*dz;
    nextM=travelM+advance;
  end RayAdvance;

  model RayLight "Glass, scene lights and the distant sky at a ray contact"
    input Real r,g,b,opacity,cutoff,cosine,reflectedR,reflectedG,reflectedB;
    input Real placed,emission,sunUp,moon,lampR,lampG,lampB,distanceM,farM,skyR,skyG,skyB;
    input Real haze,fill,submerged,opaque;
    output Real red,green,blue,alpha;
  protected
    Real cr,cg,cb;
    WindowLight glass(cosine=cosine,r=r,g=g,b=b,opacity=opacity,
      skyR=reflectedR,skyG=reflectedG,skyB=reflectedB);
    SurfaceLight lit(r=cr,g=cg,b=cb,emission=emission,sunUp=sunUp,moon=moon,
      lampR=lampR,lampG=lampG,lampB=lampB);
    ScenePixel air(litRed=lit.red,litGreen=lit.green,litBlue=lit.blue,
      glowRed=0,glowGreen=0,glowBlue=0,waterPath=0,fill=fill,
      haze=noEvent(if submerged>0.5 or alpha<opaque then haze else 0));
    SurfaceDetail.Ramp fade(value=distanceM,lower=2000,upper=farM);
  equation
    cr=noEvent(if cutoff<0 then glass.red else r);
    cg=noEvent(if cutoff<0 then glass.green else g);
    cb=noEvent(if cutoff<0 then glass.blue else b);
    alpha=noEvent(if cutoff<0 then glass.alpha else 1);
    red=noEvent(if placed>0.5 then air.red else cr+fade.fraction*(skyR-cr));
    green=noEvent(if placed>0.5 then air.green else cg+fade.fraction*(skyG-cg));
    blue=noEvent(if placed>0.5 then air.blue else cb+fade.fraction*(skyB-cb));
  end RayLight;

  model RayLayer "Front-to-back accumulation through partly transparent surfaces"
    input Real frontR,frontG,frontB,through,r,g,b,opacity;
    output Real red,green,blue,remaining;
  equation
    red=frontR+through*opacity*r;
    green=frontG+through*opacity*g;
    blue=frontB+through*opacity*b;
    remaining=through*(1-opacity);
  end RayLayer;

  model RayScene "Composite the visible air column between transparent layers and the first solid hit"
    input Real frontR,frontG,frontB,through,airR,airG,airB,opacity,solidR,solidG,solidB;
    output Real red,green,blue,alpha;
  equation
    red=frontR+through*(airR+(1-opacity)*solidR);
    green=frontG+through*(airG+(1-opacity)*solidG);
    blue=frontB+through*(airB+(1-opacity)*solidB);
    alpha=1;
  end RayScene;
  annotation(Documentation(info="<html>
<p>Start with <a href=\"modelica://Rumoca.Rendering.ViewSample.ScreenPoint\">ScreenPoint</a>
for upper-left image coordinates. Use
<a href=\"modelica://Rumoca.Rendering.ViewSample.PrimaryRay\">PrimaryRay</a> for a sample and
eye in the same three-dimensional frame. In camera coordinates, forward points along negative
Z.</p>
</html>"));
end ViewSample;
