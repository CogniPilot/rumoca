// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.IihrWaveBasin.OnrTumblehome;
package Trial "IIHR Case 3.12-000 and the Wageningen 1.1-2 shaft-speed record"
  constant Real L=3.147 "IIHR model waterline length in metres";
  constant Real U=1.11 "Reference tow speed in metres per second";
  constant Real pi=3.141592653589793;
  constant Real amplitude=.01*L, k=2*pi/L, slope=k*amplitude;
  constant Real angularRate=(sqrt(9.80665*k)+k*U)*slope;
  constant Real wakePeriod=12.8, wakeInterval=.04, damping=9, waterDepth=3;
  constant Real forwardPerpendicular=1.625, probeStarboard=.1;

  constant Real designRpm=538, turnRelease=-5, midship=forwardPerpendicular-L/2;
  constant Real idleStart=-100000, unlimited=1e9;

  model TurnGuide "Schematic tangent and steady circle through the SIMMAN 5.2.3 right-angle checkpoint"
    output Real initialNorth,initialSurge,initialRpm,startEast,markEast,markNorth,entryEast,radius,centerNorth;
  protected
    Real transfer;
  equation
    initialNorth=turnRelease;
    initialSurge=U;
    initialRpm=designRpm;
    startEast=midship;
    radius=3.19*L/2;
    transfer=1.32*L;
    markEast=midship+2.35*L;
    markNorth=turnRelease+transfer;
    entryEast=markEast-sqrt(radius^2-(transfer-radius)^2);
    centerNorth=turnRelease+radius;
  end TurnGuide;

  model TurnCrossing "Interpolate midship motion at the first port crossing of 90 or 180 degrees"
    input Real lastHeading,lastEast,lastNorth,heading,east,north,halfTurn;
    output Real crossed,advance,transfer;
  protected
    Real angle,f;
  equation
    angle=noEvent(if halfTurn>0 then pi else pi/2);
    crossed=noEvent(if lastHeading<angle and heading>=angle then 1 else 0);
    f=crossed*(angle-lastHeading)/max(1e-15,heading-lastHeading);
    advance=(lastEast+f*(east-lastEast)+midship*(cos(angle)-1))/L;
    transfer=(lastNorth+f*(north-lastNorth)-turnRelease+midship*sin(angle))/L;
  end TurnCrossing;

  model BasinDrive "Tow prescribes track, a port turn prescribes helm and calm water"
    input Real turning,towing,shaft,rudder,speed,calm,degrees,startSeconds;
    output Real generatorStart,basinContact,shaftDemand,helm,tow,towSpeed,waveDirection,waveAmplitude;
  equation
    generatorStart=noEvent(if turning>0 then idleStart else startSeconds);
    basinContact=1;
    shaftDemand=noEvent(if turning>0 then designRpm elseif towing>0 then 0 else shaft);
    helm=noEvent(if turning>0 then 35 elseif towing>0 then 0 else rudder);
    tow=noEvent(if turning>0 then 0 else towing);
    towSpeed=noEvent(if turning>0 then U else speed);
    waveDirection=noEvent(if turning>0 then 0 else degrees*pi/180);
    waveAmplitude=noEvent(if turning>0 or calm>0 then 0 else amplitude);
  end BasinDrive;

  model BasinAdvance "Bound the wake backlog while the previous batch is in flight"
    input Real elapsed,prior,ready,busy,replay,seconds,stopSeconds;
    output Real dt,steps,remainder,shaftDelta,helmDelta;
  protected
    Real queued,available;
  equation
    dt=min(.15,max(0,elapsed));
    queued=min(4*wakeInterval,prior+dt);
    available=noEvent(if ready>0 and (replay<=0 or seconds<stopSeconds) then 1 else 0);
    steps=noEvent(if busy>0 or available<=0 then 0 else min(4,floor(queued/wakeInterval)));
    remainder=noEvent(if available>0 then queued-steps*wakeInterval else prior);
    shaftDelta=noEvent(floor(.5+steps*wakeInterval*140));
    helmDelta=noEvent(floor(.5+steps*wakeInterval*35));
  end BasinAdvance;

  model PlungerProgram "Limit peak-to-peak travel in millimetres at the selected frequency"
    input Real hz,strokeMM;
    output Real limitMM,stroke,stopSeconds;
  equation
    limitMM=noEvent(floor(min(250,155/max(1e-12,hz))));
    stroke=strokeMM/1000;
    stopSeconds=unlimited;
  end PlungerProgram;

  model TrainReadout "The train keeps crossing the basin after the plungers stop"
    input Real seconds,startSeconds,stopSeconds,trainDuration,driveDuration,plungerTravel,heading;
    output Real active,driving,canStop,remaining,travelMM,bearing;
  protected
    Real age,angle;
  equation
    age=seconds-startSeconds;
    active=noEvent(if startSeconds>=0 and age<trainDuration then 1 else 0);
    driving=noEvent(if age<driveDuration then active else 0);
    canStop=noEvent(if stopSeconds>=unlimited then driving else 0);
    remaining=-noEvent(floor(age-trainDuration));
    travelMM=noEvent(floor(1000*plungerTravel+.5));
    angle=noEvent(floor(90-heading*180/pi+.5));
    bearing=angle-360*noEvent(floor(angle/360));
  end TrainReadout;

  model TrialFrame "Reconstruct wedge travel at the east boundary in head-seas replay"
    input Real replay,seconds,plungerTravel,rudder,propAngle,waveAmplitude,waveDirection,waveNumber,waveOmega,initialPhase;
    output Real travel,blade,port,starboard,ke,kn;
  protected
    Real inferred;
  equation
    inferred=-waveAmplitude/(.36*max(1e-12,waveNumber))*sin(waveOmega*seconds+waveNumber*34.5-initialPhase);
    travel=noEvent(if replay>0 then inferred else plungerTravel);
    blade=-rudder*pi/180;
    port=propAngle;
    starboard=-propAngle;
    ke=waveNumber*cos(waveDirection);
    kn=waveNumber*sin(waveDirection);
  end TrialFrame;

  model ReplayGap "Compare physical trajectories before applying any visual offset to the measured hull"
    input Real seconds,stopSeconds,east,north,heave,measuredEast,measuredNorth,measuredHeave;
    output Real finished,tick,separation,heaveMM;
  equation
    finished=noEvent(if seconds>=stopSeconds-1e-7 then 1 else 0);
    tick=noEvent(if finished>0 then -2 else floor(seconds*10));
    separation=sqrt((east-measuredEast)^2+(north-measuredNorth)^2);
    heaveMM=1000*(heave-measuredHeave);
  end ReplayGap;

  model GaugeScale "Symmetric millimetre limits rounded outward to the next ten"
    input Real peak,seconds,stopSeconds;
    output Real span,cursor,cutoff;
  equation
    span=-10*noEvent(floor(-max(.04,peak)*100));
    cursor=300*seconds/stopSeconds;
    cutoff=seconds+1e-8;
  end GaugeScale;

  model GaugePoint "One sample on the common experimental and computed trace axes"
    input Real seconds,stopSeconds,height,span;
    output Real x,y;
  equation
    x=300*seconds/stopSeconds;
    y=40-39*height*1000/span;
  end GaugePoint;

  model BasinSettings "Sampling contract between the ship and its periodic displacement wake"
    output Real period,wakeStep,substeps,vesselStep,helmDelay,edgeDamping,depth,sections,cutIntervals,startSeconds;
  equation
    period=wakePeriod;
    wakeStep=wakeInterval;
    substeps=4;
    vesselStep=wakeStep/substeps;
    helmDelay=.5*vesselStep;
    edgeDamping=damping;
    depth=waterDepth;
    sections=6;
    cutIntervals=160;
    startSeconds=idleStart;
  end BasinSettings;

  model BowGauge "Case 3.12 probe beside the forward perpendicular, rotating with the ship"
    input Real east,north,heading,pitch,roll,waveNumber,waveOmega,seconds;
    input Real waveDirection,waveAmplitude,initialPhase;
    output Real probeEast,probeNorth,incident;
  protected
    Real forward,starboard,along;
  equation
    forward=forwardPerpendicular*cos(pitch)+probeStarboard*sin(roll)*sin(pitch);
    starboard=probeStarboard*cos(roll);
    probeEast=east+forward*cos(heading)+starboard*sin(heading);
    probeNorth=north+forward*sin(heading)-starboard*cos(heading);
    along=probeEast*cos(waveDirection)+probeNorth*sin(waveDirection);
    incident=waveAmplitude*cos(waveNumber*along-waveOmega*seconds+initialPhase);
  end BowGauge;

  model WaveCut "Two longitudinal cuts to port, excluding the damped part of the wake tile"
    input Real east,north,heading,strip,station;
    output Real aft,offset,probeEast,probeNorth,inside;
  protected
    Real forward;
  equation
    aft=station*.05;
    offset=noEvent(if strip<1 then .49 else 1.14);
    forward=forwardPerpendicular-aft;
    probeEast=east+forward*cos(heading)-offset*sin(heading);
    probeNorth=north+forward*sin(heading)+offset*cos(heading);
    inside=noEvent(if max(abs(probeEast-east),abs(probeNorth-north))<.30*wakePeriod then 1 else 0);
  end WaveCut;

  model BasinMotion "Convert the workshop's starboard-down coordinates to basin east, north, up"
    input Real stamp, x, y, z, phi, theta, psi, uBody, vBody, wBody, pBody, qBody, rBody, rudder, probe;
    output Real seconds, gauge, east, north, heave, roll, pitch, heading;
    output Real surge, sway, w, p, q, yawRate, helm;
  equation
    seconds=stamp*L/U;
    gauge=probe*L;
    east=x*L;
    north=-y*L;
    heave=-z*amplitude;
    roll=phi*slope;
    pitch=theta*slope;
    heading=-psi*slope;
    surge=uBody*U;
    sway=-vBody*U;
    w=-wBody*U;
    p=pBody*angularRate;
    q=qBody*angularRate;
    yawRate=-rBody*angularRate;
    helm=-rudder;
  end BasinMotion;

  model BasinRelease "Prescribe the measured release phase at the bow wave probe"
    input Real heading;
    output Real shaftDemand, initialRpm, tow, waveAmplitude, waveDirection, initialPhase;
  equation
    shaftDemand=designRpm;
    initialRpm=shaftDemand;
    tow=0;
    waveAmplitude=amplitude;
    waveDirection=pi;
    initialPhase=k*(forwardPerpendicular*cos(heading)+probeStarboard*sin(heading));
  end BasinRelease;

  model TrialShaft "Records round timestamps differently. Integrate signed revolutions by trapezoids"
    input Real seconds, stamp, rps, priorSeconds, priorRpm, priorAngle;
    output Real aligned, rpm, angle;
  equation
    aligned=noEvent(if abs(seconds-stamp*L/U)<=.00005 then 1 else 0);
    rpm=rps*60;
    angle=priorAngle+(seconds-priorSeconds)*(priorRpm+rpm)*pi/60;
  end TrialShaft;

  model TrialBlend "Interpolate within the valid interval, holding the first and last samples"
    input Real seconds, first, last;
    output Real mix;
  equation
    mix=noEvent(if last>first then min(1,max(0,(seconds-first)/max(1e-15,last-first))) else 0);
  end TrialBlend;

  model TrialValue
    input Real a, b, mix;
    output Real value;
  equation
    value=a+mix*(b-a);
  end TrialValue;

  model BladePose "Transform the W2025 port blade to diameter units, rotating about negative X"
    input Real diameter, turns;
    output Real scale, qx, qw;
  protected
    Real halfAngle;
  equation
    scale=1/diameter;
    halfAngle=-pi*noEvent(if turns<0 then turns+floor(-turns) else turns-floor(turns));
    qx=sin(halfAngle);
    qw=cos(halfAngle);
  end BladePose;

  model BladePanel "Weight adjacent normals by area and accumulate six times the signed volume"
    input Real area, offset, prior;
    output Real weight, volume6;
  equation
    weight=2*area;
    volume6=prior+weight*offset;
  end BladePanel;

  model BladeSide "A closed fluid boundary can have the opposite winding to the solid"
    input Real wallVolume6, bladeVolume6, alignment;
    output Real sameSide;
  equation
    sameSide=noEvent(if wallVolume6*bladeVolume6*alignment>0 then 1 else 0);
  end BladeSide;

  model BladeSplit "Bisect along the longest axis until a leaf holds at most twelve panels"
    input Real width, height, depth, count;
    output Real axis, middle;
  equation
    axis=noEvent(if width>=max(height,depth) then 0 else if height>=depth then 1 else 2);
    middle=noEvent(if count<=12 then 0 else floor(count/2));
  end BladeSplit;

  model GaugeError "Resample the simulated elevation onto the instrument clock before computing RMS"
    input Real seconds, first, last, a, b, measured, previousSum, count;
    output Real value, sumSquared, rmse;
  protected
    Real weight;
  equation
    weight=noEvent(if last>first then (seconds-first)/max(1e-15,last-first) else 0);
    value=a+weight*(b-a);
    sumSquared=previousSum+(value-measured)^2;
    rmse=sqrt(sumSquared/(count+1));
  end GaugeError;

  model WakeClock "Keep three wake steps of history, then track the solver clock without skipping frames"
    input Real prior, newest, stopSeconds, elapsed, wakeStep, running;
    output Real seconds, playing;
  protected
    Real drift, rate, latest;
  equation
    latest=min(stopSeconds,newest);
    drift=latest-prior-3*wakeStep;
    playing=noEvent(if running>0 or latest-prior>=3*wakeStep-1e-8 then 1 else 0);
    rate=min(1.1,max(.9,1+1.5*drift));
    seconds=noEvent(if playing>0 then min(latest,prior+max(0,elapsed)*rate) else prior);
  end WakeClock;
end Trial;
