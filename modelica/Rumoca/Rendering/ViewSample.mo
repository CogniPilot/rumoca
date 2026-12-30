within Rumoca.Rendering;
package ViewSample "Coordinate, visibility and radiance equations for primary view samples"
  model ScreenPoint "Upper-left pixel coordinates to clip coordinates"
    input Real px,py,width,height;
    output Real clipX,clipY;
  equation
    clipX = 2*px/width - 1;
    clipY = 1 - 2*py/height;
  end ScreenPoint;

  model DepthRange "Ray length from reversed perspective depth. Clear depth means sky"
    input Real depth,nearM,farM,forwardCosine;
    output Real rangeM;
  protected
    Real forwardM;
  equation
    forwardM = nearM/(depth + (1 - depth)*nearM/farM);
    rangeM = noEvent(if depth <= 0 then -1 else forwardM/max(1e-6,forwardCosine));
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
end ViewSample;
