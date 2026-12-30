within Rumoca.Rendering;
package EarthAtmosphere "Spatial sampling, visibility and transport for local atmospheric volumes"
  model NoiseSite "Smooth trilinear lookup on a periodic 64-cell vapor field"
    input Real x,y,z,octave;
    output Real u,v,w;
  protected
    Real frequency,offset,px,py,pz,fx,fy,fz;
  equation
    frequency = noEvent(if octave < 0.5 then 1 elseif octave < 1.5 then 2.11
      elseif octave < 2.5 then 4.37 elseif octave < 3.5 then 3.77
      elseif octave < 4.5 then 3.51 elseif octave < 5.5 then 3.99
      elseif octave < 6.5 then 8.9 elseif octave < 7.5 then 18.4
      elseif octave < 8.5 then 38.3 elseif octave < 9.5 then 79.3
      elseif octave < 10.5 then 430 elseif octave < 11.5 then 2.1 else 4.3);
    offset = noEvent(if octave < 0.5 then 0 elseif octave < 1.5 then 13.2
      elseif octave < 2.5 then -9.4 else 0);
    px = x*frequency + offset;
    py = y*frequency + offset;
    pz = z*frequency + offset;
    fx = px - noEvent(floor(px));
    fy = py - noEvent(floor(py));
    fz = pz - noEvent(floor(pz));
    u = (noEvent(floor(px)) + fx*fx*(3 - 2*fx) + 0.5)/64;
    v = (noEvent(floor(py)) + fy*fy*(3 - 2*fy) + 0.5)/64;
    w = (noEvent(floor(pz)) + fz*fz*(3 - 2*fz) + 0.5)/64;
  end NoiseSite;

  model Slabs "Low and middle cloud boundaries in kilometres"
    input Real baseM,topM;
    output Real lowBase,lowTop,midBase,midTop;
  equation
    lowBase = baseM/1000;
    lowTop = topM/1000;
    midBase = lowTop + 1.1;
    midTop = lowTop + 2.7;
  end Slabs;

  model CloudBand "Coverage and fractional altitude in the occupied stratum"
    input Real z,lowBase,lowTop,midBase,midTop,lowCover,midCover;
    output Real height,cover,middle,inside;
  protected
    Real base,ceiling;
  equation
    middle = noEvent(if z > lowTop then 1 else 0);
    base = noEvent(if middle > 0 then midBase else lowBase);
    ceiling = noEvent(if middle > 0 then midTop else lowTop);
    cover = noEvent(if middle > 0 then midCover else lowCover);
    height = (z - base)/max(1e-6,ceiling - base);
    inside = noEvent(if cover > 0 and height > 0 and height < 1 then 1 else 0);
  end CloudBand;

  model Warp "Displacement of the turbulent core and the eroded boundary"
    input Real x,y,z,noise,fine;
    output Real px,py,pz;
  protected
    Real eddy;
  equation
    eddy = noise - 0.5;
    px = x + noEvent(if fine > 0 then 0.038 else 0.21)*eddy;
    py = y + noEvent(if fine > 0 then 0.035 else -0.14)*eddy;
    pz = z + noEvent(if fine > 0 then -0.057 else 0.18)*eddy;
  end Warp;

  model Curl "Bend the fine structure with decorrelated velocity components"
    input Real x,y,z,nx,ny,nz;
    output Real px,py,pz;
  equation
    px = x + 0.12*(nx - 0.5);
    py = y + 0.12*(ny - 0.5);
    pz = z + 0.12*(nz - 0.5);
  end Curl;

  model VaporMix "Mean field or zero-mean perturbation from the retained octaves"
    input Real n0,n1,n2,n3,w0,w1,w2,w3,fine;
    output Real mass;
  equation
    mass = noEvent(if fine > 0 then 0 else 0.5) +
      w0*(n0 - 0.5) + w1*(n1 - 0.5) + w2*(n2 - 0.5) + w3*(n3 - 0.5);
  end VaporMix;

  model Erode "Only the transition band needs high-frequency detail"
    input Real mass,threshold,shadow,detail;
    output Real enabled;
  equation
    enabled = noEvent(if shadow > 0 or detail <= 0 or abs(mass - threshold) > 0.31 then 0 else 1);
  end Erode;

  model KeyLight "Blend solar and lunar directions at twilight"
    input Real sunX,sunY,sunZ,moonX,moonY,moonZ,illumination;
    output Real x,y,z;
  protected
    Real t,weight;
  equation
    t = min(1,max(0,-sunZ/0.08));
    weight = noEvent(if illumination > 0 then t*t*(3 - 2*t) else 0);
    x = sunX + (moonX - sunX)*weight;
    y = sunY + (moonY - sunY)*weight;
    z = sunZ + (moonZ - sunZ)*weight;
  end KeyLight;

  model LightTap "Angular quadrature samples for cloud self-shadowing and diffuse skylight"
    input Real index,quality,skylight;
    output Real skyOffset,skyWeight,skyStep,coarse;
  equation
    skyOffset = noEvent(if index < 0.5 then 0.135 else 0.58);
    skyWeight = noEvent(if index < 0.5 then 0.29 else 0.64);
    skyStep = noEvent(if index < 0.5 then 0.09 else 0.19);
    coarse = noEvent(if quality < 1.5 or index > 1 or (skylight > 0 and index > 0) then 1 else 0);
  end LightTap;

  model Span "Clip the occupied atmospheric path against the opaque hit"
    input Real lowBase,lowTop,midBase,midTop,lowCover,midCover,eyeZ,rayZ,limitKm;
    output Real entry,exitDistance;
  protected
    Real bottom,top,dz,a,b;
  equation
    bottom = noEvent(if lowCover > 0 then lowBase else midBase);
    top = noEvent(if midCover > 0 then midTop else lowTop);
    dz = noEvent(if abs(rayZ) < 1e-5 then 1e-5 else rayZ);
    a = (bottom - eyeZ)/dz;
    b = (top - eyeZ)/dz;
    entry = max(0,min(a,b));
    exitDistance = noEvent(if lowCover <= 0 and midCover <= 0 then 0 else min(min(38,limitKm),max(a,b)));
  end Span;

  model CloudBudget "Static capacities for bounded quadrature along a view or light ray"
    constant Integer maxSteps=128;
    constant Integer directCapacity=6;
    constant Integer skyCapacity=2;
  end CloudBudget;

  model CloudMarch "Choose the light quadrature once for the visible part of the cloud ray"
    input Real detail,entry,exitDistance;
    output Real enabled,quality,skyEnabled;
  equation
    enabled = noEvent(if entry < exitDistance then 1 else 0);
    quality = min(2,max(0,detail));
    skyEnabled = noEvent(if quality > 0.5 then 1 else 0);
  end CloudMarch;

  model CloudStep "End the march behind opaque cloud or at the clipped scene depth"
    input Real cursor,exitDistance,opacity;
    output Real enabled;
  equation
    enabled = noEvent(if cursor < exitDistance and opacity <= 0.992 then 1 else 0);
  end CloudStep;

  model CloudLighting "Skip secondary rays in cells with negligible vapor"
    input Real mass;
    output Real enabled;
  equation
    enabled = noEvent(if mass < 0.001 then 0 else 1);
  end CloudLighting;

  model Jitter "Interleaved gradient phase in pixel coordinates"
    input Real x,y;
    output Real phase;
  protected
    Real s,t;
  equation
    s = 0.06711*x + 0.005838*y;
    t = 52.982*(s - noEvent(floor(s)));
    phase = t - noEvent(floor(t));
  end Jitter;

  model SampleDepth "Shift the sample inside its interval without changing the optical width"
    input Real distance,width,phase;
    output Real position;
  equation
    position = distance + 0.32*(phase - 0.5)*width;
  end SampleDepth;

  model Over "Composite premultiplied radiance or add a straight-alpha segment behind it"
    input Real r,g,b,a,behindR,behindG,behindB,behindA,straight;
    output Real red,green,blue,alpha;
  protected
    Real gain;
  equation
    gain = (1 - a)*noEvent(if straight > 0 then behindA else 1);
    red = r + gain*behindR;
    green = g + gain*behindG;
    blue = b + gain*behindB;
    alpha = a + (1 - a)*behindA;
  end Over;

  model DeckTap "Midpoint shadow ray through one cloud deck"
    input Real base,top,eyeZ,rayZ,samples,index;
    output Real width,stride,distance;
  equation
    width = (top - base)/(samples*rayZ);
    stride = min(0.35,width*0.49);
    distance = (base - eyeZ)/rayZ + (index + 0.5)*width;
  end DeckTap;

  model ShadowProbe "Project a receiver onto the sea-level shadow field"
    input Real x,y,z,sunX,sunY,sunZ,quality;
    output Real east,north,up,count,atlasCount,shade;
  equation
    up = max(0.035,sunZ);
    east = x - z*sunX/up;
    north = y - z*sunY/up;
    count = 4 + 2*min(2,max(0,quality));
    atlasCount = 4 + 4*quality;
    shade = noEvent(if quality < 1.5 then 1 else 0);
  end ShadowProbe;

  model ShadowCapture "Two camera-centred survey squares share the shadow target"
    input Real u,v,centerX,centerY;
    output Real x,y;
  protected
    Real width;
  equation
    width = noEvent(if u < 0.5 then 12 else 48);
    x = centerX + (2*u - noEvent(floor(2*u)) - 0.5)*width;
    y = centerY + (v - noEvent(floor(v)) - 0.5)*width;
  end ShadowCapture;

  model ShadowLookup "Near and far atlas UVs and their normalized contributions"
    input Real x,y,centerX,centerY;
    output Real nearU,nearV,farU,farV,nearWeight,farWeight;
  protected
    Real dx,dy,reach,nearEdge,farEdge,fade;
  equation
    dx = x - centerX;
    dy = y - centerY;
    reach = max(abs(dx),abs(dy));
    nearU = dx/24 + 0.25;
    nearV = dy/12 + 0.5;
    farU = dx/96 + 0.75;
    farV = dy/48 + 0.5;
    nearEdge = min(1,max(0,(reach - 4.8)/1.1));
    farEdge = min(1,max(0,(reach - 20)/3.5));
    fade = 1 - farEdge*farEdge*(3 - 2*farEdge);
    farWeight = nearEdge*nearEdge*(3 - 2*nearEdge)*fade;
    nearWeight = fade - farWeight;
  end ShadowLookup;

  model Shaft "Illuminated air path below the lower deck, in kilometres"
    input Real base,eyeZ,rayZ,limitKm,quality,sunZ;
    output Real distance,fade;
  protected
    Real span,t;
  equation
    span = min(10,min(limitKm,(base - eyeZ)/max(0.001,rayZ)));
    distance = noEvent(if quality < 0.5 or sunZ <= 0 or rayZ <= 0 or span < 0.15 then 0 else span);
    t = min(1,max(0,rayZ/0.11));
    fade = t*t*(3 - 2*t);
  end Shaft;

  model RayTap "Jittered path quadrature shared by both shadow techniques"
    input Real index,phase,distance,count;
    output Real position,weight;
  equation
    position = (index + phase)*distance/count;
    weight = 1/count;
  end RayTap;

  model RayLimit "Nearest opaque object or open space along a view ray"
    input Real eyeDepth,viewZ,entry,exitDistance;
    output Real limitKm,clipDistance,depthM,receiver;
  protected
    Real axis;
  equation
    axis = max(1e-5,abs(viewZ));
    limitKm = noEvent(if eyeDepth < 0 then 1e7 else eyeDepth*0.001/axis);
    clipDistance = min(limitKm,exitDistance);
    depthM = max(35,entry*1000)*axis;
    receiver = noEvent(if limitKm < 48 then 1 else 0);
  end RayLimit;

  model LayerSample "Select a clear, cached or ray-marched volume for the current eye"
    input Real eyeDepth,viewZ,entry,exitDistance,clipX,clipY,clipW;
    output Real limitKm,clipDistance,depthM,receiver,march,cached,u,v;
  protected
    RayLimit bounds(eyeDepth=eyeDepth,viewZ=viewZ,entry=entry,exitDistance=exitDistance);
    Real scale;
  equation
    limitKm = bounds.limitKm;
    clipDistance = bounds.clipDistance;
    depthM = noEvent(if eyeDepth>=0 then 0 else bounds.depthM);
    receiver = bounds.receiver;
    cached = noEvent(if clipDistance>entry and limitKm>=exitDistance and
      max(abs(clipX),abs(clipY))<clipW then 1 else 0);
    march = noEvent(if clipDistance>entry then 1-cached else 0);
    scale = 0.5/max(1e-15,clipW);
    u = clipX*scale+0.5;
    v = clipY*scale+0.5;
    annotation(Documentation(info="<html><p>The cached view stores the whole cloud column. Sample it only for an unobstructed ray within the saved frustum. An opaque surface inside the layer needs a shorter integration. A surface before the entry receives only atmospheric lighting.</p></html>"));
  end LayerSample;

  model DisplayLayer "Receiver shadow with shaft light in front of the cloud layer"
    input Real r,g,b,a,beam,airR,airG,airB,airAlpha;
    output Real red,green,blue,alpha;
  protected
    Real opacity,gain,amount;
  equation
    opacity = 1 - (1 - a)*sqrt(max(0,beam));
    amount = airAlpha + (1 - airAlpha)*opacity;
    alpha = noEvent(if amount<0.001 then 0 else amount);
    gain = 1/max(0.001,alpha);
    red = gain*(airR + (1 - airAlpha)*r);
    green = gain*(airG + (1 - airAlpha)*g);
    blue = gain*(airB + (1 - airAlpha)*b);
  end DisplayLayer;
end EarthAtmosphere;
