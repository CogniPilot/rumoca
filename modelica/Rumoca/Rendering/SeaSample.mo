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

  model VesselPatch "Crossfade the periodic spectrum and locate the finer bow patch"
    input Real east,north,heading,span,period,patchEnabled;
    output Real blend,u,v,inside;
  protected
    Real distance_m,t,x,y;
  equation
    distance_m=sqrt(east^2+north^2);
    t=min(1,max(0,(distance_m/period-0.35)/0.14));
    blend=t^2*(3-2*t);
    x=(east*cos(heading)+north*sin(heading))/max(1e-6,span);
    y=(north*cos(heading)-east*sin(heading))/max(1e-6,span);
    u=32*(x-noEvent(floor(x)));
    v=32*(y-noEvent(floor(y)));
    inside=noEvent(if patchEnabled>0 and distance_m<0.5*span then 1 else 0);
  end VesselPatch;

  model HarborWave "Combine incident waves, long swell and the vessel response inside the breakwater"
    input Real east,north,ready,incident,amplitude,phase,centerE,centerN,kE,kN,vessel;
    output Real height;
  protected
    Real t,harbor,swell;
  equation
    t=min(1,max(0,(sqrt(((east-46)/27)^2+((north-17)/16)^2)-0.45)/0.65));
    harbor=0.32+0.68*t^2*(3-2*t);
    swell=amplitude*sin(phase+(east-centerE)*kE+(north-centerN)*kN);
    height=harbor*(ready*((8192*incident+32768)*16/65535-8)+swell+vessel);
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
end SeaSample;
