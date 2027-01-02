within Rumoca.Rendering;
package SeaSample "Sample the incident sea, a moving vessel patch and local capillary waves"
  model ShortPhase "Project an unwrapped mode to the viewer clock between solver releases"
    input Real phase,previous,interval,delay,previousRate;
    output Real rate,angle;
  protected
    Real change,estimate,offset;
  equation
    change=phase-previous;
    estimate=change/max(1e-12,interval);
    rate=noEvent(if interval>0 then (if interval<.4 and abs(estimate)<10 then estimate else 0)
      else if interval<0 then 0 else previousRate);
    offset=min(.08,max(-.08,delay));
    angle=phase+offset*rate;
  end ShortPhase;

  model Encode "Quantize metres to an unsigned pair of texture channels"
    input Real height,tile;
    output Real word;
  protected
    Real scaled;
  equation
    scaled=noEvent(if tile>0 then 65535*min(1,max(0,(height+8)/16))
      else 32768+min(3.99987,max(-4,height))*8192);
    word=noEvent(floor(scaled+.5));
  end Encode;

  model Decode "Metres at an interpolated unsigned sample"
    input Real word,tile;
    output Real height;
  equation
    height=noEvent(if tile>0 then word*16/65535-8 else (word-32768)/8192);
  end Decode;

  model Tile "Incident field stored over the full sixteen metre range"
    input Real r,g,b,a,blend;
    output Real height;
  protected
    Decode level(word=(1-blend)*(65280*r+255*g)+blend*(65280*b+255*a),tile=1);
  equation
    height=level.height;
  end Tile;

  model Spectrum "Two time slices stored as normalized high and low byte pairs"
    input Real r,g,b,a,blend;
    output Real height;
  protected
    Decode level(word=(1-blend)*(65280*r+255*g)+blend*(65280*b+255*a),tile=0);
  equation
    height=level.height;
  end Spectrum;

  model PackedSample "Bilinear sampling of two packed time slices at a fractional grid index"
    input Real sw,se,nw,ne,column,row,tile;
    output Real height;
  protected
    BasinView.Pair pair(a=sw,b=se,c=nw,d=ne,x=column-noEvent(floor(column)),y=row-noEvent(floor(row)));
    Decode level(word=pair.value,tile=tile);
  equation
    height=level.height;
  end PackedSample;

  model VesselPatch "Locate the periodic bow field in the moving hull frame"
    input Real east,north,originEast,originNorth,heading,span,patchEnabled;
    output Real column,row,inside;
  protected
    OceanMesh.LocalAxes body(east=east,north=north,originEast=originEast,originNorth=originNorth,heading=heading);
    WaterQuery.PeriodicCell cell(east=body.along,north=body.across,period=span,count=32);
  equation
    column=cell.column;
    row=cell.row;
    inside=noEvent(if patchEnabled>0 and span>0 and (east-originEast)^2+(north-originNorth)^2<.25*span^2 then 1 else 0);
  end VesselPatch;

  model GridElevations "Total long waves for geometry and incident waves alone for breaking"
    input Real tile,full,incident,wakeAvailable,hullOnly,weight;
    output Real total,ambient;
  protected
    Real base;
  equation
    base=noEvent(if wakeAvailable<=0 then full elseif hullOnly>0 then 0 else incident);
    ambient=tile+base;
    total=ambient+weight*(full-base);
    annotation(Documentation(info="<html><p>The incident tile and spectrum may be delivered together or separately. In hull-only mode the tile already carries the incident sea. Only the hull contribution fades towards the periodic seam. Use the ambient output to test for wind-driven whitecaps.</p></html>"));
  end GridElevations;

  model HarborWave "Shelter the ambient sea and add local bow displacement in metres"
    input Real east,north,tide,spectralHeight,amplitude,phase,centerE,centerN,kE,kN,bow;
    output Real height;
  protected
    OceanMesh.HarborGain shelter(east=east,north=north);
    OceanMesh.SwellPhase swell(east=east,north=north,originEast=centerE,originNorth=centerN,phase=phase,kx=kE,ky=kN);
    OceanMesh.SurfaceLevel sea(tide=tide,gain=shelter.gain,amplitude=amplitude,phase=swell.angle,spectralHeight=spectralHeight);
  equation
    height=sea.height+bow;
    annotation(Documentation(info="<html><p>The breakwater attenuates swell and the long-wave spectrum. The bow patch records displacement generated locally at the hull and retains its full amplitude. Pass zero tide for a height relative to the mean surface.</p></html>"));
  end HarborWave;

  model Bed "Water column above the local surveyed sea floor"
    input Real level,bed,inside;
    output Real depth;
  equation
    depth=noEvent(if inside>0 then level+13.7-18*bed else 15);
  end Bed;

  model ShortWeight "Fade unresolved local ripples with range and wind speed"
    input Real range_m,speed;
    output Real weight;
  protected
    Real far,wind;
  equation
    far=min(1,max(0,(range_m-12)/44));
    wind=min(1,max(0,(speed-2)/3));
    weight=(1-far^2*(3-2*far))*wind^2*(3-2*wind);
  end ShortWeight;

  model ShortMode "One wind-aligned Fourier component and its ENU gradient"
    input Real east,north,alongE,alongN,kAlong,kAcross,amplitude,phase;
    output Real height,slopeE,slopeN;
  protected
    Real argument,derivative;
  equation
    argument=(east*alongE+north*alongN)*kAlong+(north*alongE-east*alongN)*kAcross+phase;
    height=amplitude*cos(argument);
    derivative=-amplitude*sin(argument);
    slopeE=derivative*(kAlong*alongE-kAcross*alongN);
    slopeN=derivative*(kAlong*alongN+kAcross*alongE);
  end ShortMode;

  model WaveGradient "Centered one metre samples with local capillary detail"
    input Real center,east,west,north,south,fade,detail,detailE,detailN;
    output Real height,slopeE,slopeN;
  equation
    height=fade*center+detail;
    slopeE=fade*0.5*(east-west)+detailE;
    slopeN=fade*0.5*(north-south)+detailN;
  end WaveGradient;

  model SeaIntersection "Initial ray crossing of the mean surface seen from air or water"
    input Real eyeDepth,altitude,tide,rayZ;
    output Real distance_m,correction,fade,visible;
  protected
    Real side,cosine,t;
  equation
    side=noEvent(if eyeDepth>0 then -1 else 1);
    cosine=-side*rayZ;
    visible=noEvent(if cosine>0 then 1 else 0);
    correction=side/max(0.0001,cosine);
    distance_m=min(5000,max(0.01,(altitude-tide)*correction));
    t=min(1,max(0,(distance_m-75)/185));
    fade=1-t^2*(3-2*t);
  end SeaIntersection;
  annotation(Documentation(info="<html>
<p><code>ShortPhase</code> expects unwrapped phase at successive solver releases. The
displayed phase extrapolates by at most 0.08 s either way. A negative interval discards the
previous rate when playback moves backwards.</p>
</html>"));
end SeaSample;
