// SPDX-License-Identifier: Apache-2.0
within RumPakStd;
package Training "Policy inputs, actuators and scores shared by rollouts and live vehicles"
  constant Real pi=3.141592653589793;

  model Rollout "Controller cadence in FMU steps and nominal start conditions"
    constant Real dt=.01, seaStates[4]={0,.45,1.1,1.5};
    constant Integer sailSteps=80, piccardSteps=20, droneSteps=20, acroSteps=5, acroDecisions=48;
    constant Integer boatSteps=80, basinSteps=36, duckSteps=15, duckLanes=4;
    constant Integer sharkSteps=32, gullSteps=16, mantaSteps=26, whaleSteps=28;
    constant Integer droneMode=0, acroMode=2;
    constant Real piccardSpawn[3]={-900,-200,-7};
    constant Real sharkSpawn[12]={0,-28,6,0,2,-25,2,6,0,-900,-200,-7};
    constant Real gullStroke=.3, mantaActuation[3]={.34,0,60};
    constant Real gullSpawn[3]={0,0,10}, gullPilot[4]={1,0,0,0};
    constant Real mantaSpawn[3]={0,0,-8}, mantaBed=-50;
    constant Real whaleSpawn[3]={-900,-200,-10}, whalePilot[4]={1,0,.4,-1};
  end Rollout;

  model TrainingAngle
    input Real degrees;
    output Real radians;
  equation
    radians=degrees*pi/180;
  end TrainingAngle;

  model SailStart "Point of sail and launch conditions from independent uniform samples"
    input Real tack, course, bearing, breeze, launch, error, sea, presets;
    output Real pointOfSail, windEast, windNorth, launchSpeed, launchHeading, seaIndex;
  protected
    Real side, fromWind, speed;
  equation
    side=noEvent(if tack<.5 then -1 else 1);
    pointOfSail=side*(45+135*course)*(pi/180);
    fromWind=2*pi*bearing;
    speed=2+9*breeze;
    windEast=-speed*cos(fromWind);
    windNorth=-speed*sin(fromWind);
    launchSpeed=.7+1.8*launch;
    launchHeading=fromWind-pointOfSail+(error-.5)*.65;
    seaIndex=noEvent(floor(sea*presets));
  end SailStart;

  model SailLaunch
    input Real cat, phase, waveNumber, bearing;
    output Real launchEast, launchNorth, launchHeight, manualHelm, deckManual, ballastManual, manualJibAssist;
  protected
    Real offset;
  equation
    offset=(phase-.5)*2*pi/max(waveNumber,1e-12);
    launchEast=-900+offset*cos(bearing);
    launchNorth=-200+offset*sin(bearing);
    launchHeight=noEvent(if cat>0 then .20 else .069);
    manualHelm=1;
    deckManual=1;
    ballastManual=1;
    manualJibAssist=0;
  end SailLaunch;

  model SailCourse "From angle is positive to port and continuous through the tack seam as a sin/cos pair"
    input Real windEast, windNorth, heading, pointOfSail;
    output Real angle, goal, error;
  protected
    Real fromWind;
  equation
    fromWind=atan2(-windNorth,-windEast);
    angle=atan2(sin(fromWind-heading),cos(fromWind-heading));
    goal=fromWind-pointOfSail;
    error=goal-heading;
  end SailCourse;

  model SailObservation
    input Real windEast, windNorth, heading, pointOfSail, ve, vn, heel, yawRate, payout;
    output Real bias, wind, windSin, windCos, apparent, apparentSin, apparentCos, errorSin, errorCos;
    output Real surge, drift, heelSin, turn, sheet;
  protected
    SailCourse course(windEast=windEast,windNorth=windNorth,heading=heading,pointOfSail=pointOfSail);
    Real relative;
  equation
    bias=1;
    wind=sqrt(windEast^2+windNorth^2)/12;
    windSin=sin(course.angle);
    windCos=cos(course.angle);
    apparent=sqrt((windEast-ve)^2+(windNorth-vn)^2)/15;
    relative=atan2(vn-windNorth,ve-windEast)-heading;
    apparentSin=sin(relative);
    apparentCos=cos(relative);
    errorSin=sin(course.error);
    errorCos=cos(course.error);
    surge=(ve*cos(heading)+vn*sin(heading))/8;
    drift=(-ve*sin(heading)+vn*cos(heading))/4;
    heelSin=sin(heel);
    turn=yawRate;
    sheet=(payout-.30)/.30;
  end SailObservation;

  model SailScore
    input Real windEast, windNorth, heading, pointOfSail, ve, vn, heel, yawRate;
    output Real reward;
  protected
    SailCourse course(windEast=windEast,windNorth=windNorth,heading=heading,pointOfSail=pointOfSail);
  equation
    reward=(ve*cos(course.goal)+vn*sin(course.goal))/4-.55*(1-cos(course.error))-1.2*(1-cos(heel))-.10*yawRate^2;
  end SailScore;

  model SailTrim
    input Real traveler, jibCar, jibSheet, downhaul, outhaul, halyard, crewX, crewY;
    output Real mainCarInput, jibCarInput, jibTrimInput, downhaulInput, outhaulInput, jibHalyardInput, ballastCmdX, ballastCmdY;
  equation
    mainCarInput=(1+traveler)/2;
    jibCarInput=.53+.35*jibCar;
    jibTrimInput=(1+jibSheet)/2;
    downhaulInput=(1+downhaul)/2;
    outhaulInput=(1+outhaul)/2;
    jibHalyardInput=(1+halyard)/2;
    ballastCmdX=.72*crewX;
    ballastCmdY=2.10*crewY;
  end SailTrim;

  model DuckPace "Walking threshold for a deflected stick and fast-mode limit for backing up"
    input Real forward;
    output Real pace;
  equation
    pace=noEvent(if forward>0 then .30 elseif forward<0 then -.45 else 0);
  end DuckPace;

  model DuckTwist
    input Real forward, lateral, turn, trimX, trimY, trimYaw;
    output Real x, y, yaw, fastX, fastY, fastYaw, cmdX, cmdY, cmdYaw;
  equation
    x=forward/.3;
    y=lateral/.15;
    yaw=turn/1.4;
    fastX=max(-.70,2*forward);
    fastY=2*lateral;
    fastYaw=2*turn;
    cmdX=max(-.4,min(.3,forward+.15*trimX));
    cmdY=max(-.15,min(.15,lateral+.15*trimY));
    cmdYaw=max(-1.4,min(1.4,turn+.15*trimYaw));
  end DuckTwist;

  model DuckStep
    input Real east, north, priorEast, priorNorth, dt;
    output Real vx, vy;
  equation
    vx=(east-priorEast)/dt;
    vy=(north-priorNorth)/dt;
  end DuckStep;

  model DuckGoal
    input Real draw;
    output Real speed, forward, lateral, turn;
  equation
    speed=.08+.04*draw;
    forward=.25;
    lateral=0;
    turn=0;
  end DuckGoal;

  model DuckScore
    input Real vx, vy, speed, fallen;
    output Real reward;
  equation
    reward=noEvent(if fallen>0 then -2 else -abs(vx-speed)-.6*abs(vy));
  end DuckScore;

  model BodySpeed
    input Real yaw, east, north;
    output Real forward, port;
  equation
    forward=east*cos(yaw)+north*sin(yaw);
    port=-east*sin(yaw)+north*cos(yaw);
  end BodySpeed;

  model DroneObservation
    input Real yaw, east, north, climb, roll, pitch, targetX, targetY, targetZ;
    output Real bias, commandX, commandY, commandZ, x, y, z, bank, elevation;
  protected
    BodySpeed speed(yaw=yaw,east=east,north=north);
  equation
    bias=1;
    commandX=targetX/2;
    commandY=targetY/2;
    commandZ=targetZ;
    x=max(-1,min(1,speed.forward/2));
    y=max(-1,min(1,speed.port/2));
    z=max(-1,min(1,climb));
    bank=max(-1,min(1,roll));
    elevation=max(-1,min(1,pitch));
  end DroneObservation;

  model DroneScore
    input Real yaw, east, north, climb, roll, pitch, targetX, targetY, targetZ;
    output Real reward;
  protected
    BodySpeed speed(yaw=yaw,east=east,north=north);
  equation
    reward=1-((targetX-speed.forward)/2)^2-((targetY-speed.port)/2)^2-(targetZ-climb)^2-.1*(roll^2+pitch^2);
  end DroneScore;

  model AcroObservation
    input Real yaw, east, north, climb, roll, pitch;
    input Real x, y, z, targetX, targetY, targetZ, heading, throttle;
    output Real bias, errorX, errorY, errorZ, vx, vy, vz, bank, elevation, errorYaw, collective;
  protected
    BodySpeed offset(yaw=yaw,east=targetX-x,north=targetY-y);
    BodySpeed speed(yaw=yaw,east=east,north=north);
  equation
    bias=1;
    errorX=max(-1,min(1,offset.forward/2));
    errorY=max(-1,min(1,offset.port/2));
    errorZ=max(-1,min(1,targetZ-z));
    vx=max(-1,min(1,speed.forward/2));
    vy=max(-1,min(1,speed.port/2));
    vz=max(-1,min(1,climb));
    bank=max(-1,min(1,roll));
    elevation=max(-1,min(1,pitch));
    errorYaw=atan2(sin(heading-yaw),cos(heading-yaw))/pi;
    collective=2*throttle-1;
  end AcroObservation;

  model AcroScore
    input Real yaw, east, north, climb, roll, pitch;
    input Real x, y, z, targetX, targetY, targetZ, heading;
    output Real reward;
  equation
    reward=1-.25*((x-targetX)^2+(y-targetY)^2)-(z-targetZ)^2-.12*(east^2+north^2+climb^2)
      -.3*(1-cos(yaw-heading))-.15*(roll^2+pitch^2)-2*max(0,1-z)^2;
  end AcroScore;

  model AcroCommand
    input Real pitch, roll, throttle, yaw;
    output Real forward, left, climb, turn;
  equation
    forward=.45*pitch;
    left=.45*roll;
    climb=.35*throttle;
    turn=.6*yaw;
  end AcroCommand;

  model PiccardPose
    input Real w, x, y, z;
    output Real yaw, pitch, roll;
  equation
    yaw=atan2(2*(w*z+x*y),1-2*(y*y+z*z));
    pitch=-asin(max(-1,min(1,2*(w*y-x*z))));
    roll=atan2(2*(w*x+y*z),1-2*(x*x+y*y));
  end PiccardPose;

  model PiccardTracking
    input Real surge, yaw, heave, vx, yawRate, vz;
    output Real bias, commandX, commandYaw, commandZ, x, turn, z, reward;
  equation
    bias=1;
    commandX=surge;
    commandYaw=yaw/.4;
    commandZ=heave/.5;
    x=max(-1,min(1,vx));
    turn=max(-1,min(1,yawRate/.4));
    z=max(-1,min(1,vz/.5));
    reward=1-(vx-surge)^2-((yawRate-yaw)/.4)^2-((vz-heave)/.5)^2;
  end PiccardTracking;

  model PiccardPilot
    input Real forward, turn, lift;
    output Real x, y, yaw, z;
  equation
    x=forward;
    y=0;
    yaw=.4*turn;
    z=.5*lift;
  end PiccardPilot;

  model BasinTracking
    input Real speed, turn, surge, sway, yawRate, roll, rpm, rudder;
    output Real bias, commandX, commandYaw, x, y, yaw, bank, shaft, helm, reward;
  equation
    bias=1;
    commandX=speed/2;
    commandYaw=turn/.3;
    x=max(-1,min(1,surge/2));
    y=max(-1,min(1,sway));
    yaw=max(-1,min(1,yawRate/.3));
    bank=max(-1,min(1,roll));
    shaft=rpm/900;
    helm=rudder/35;
    reward=1-((speed-surge)/1.2)^2-((turn-yawRate)/.3)^2-.2*roll^2;
  end BasinTracking;

  model BasinPilot
    input Real throttle, turn;
    output Real shaftDemand, helm;
  equation
    shaftDemand=450*(1+throttle);
    helm=35*turn;
  end BasinPilot;

  model BoatTracking
    input Real speed, turn, surge, yawRate, roll, pitch, rpm, steering, outboard;
    output Real bias, commandX, commandYaw, x, yaw, bank, tilt, shaft, rudder, reward;
  equation
    bias=1;
    commandX=speed/5;
    commandYaw=turn/.25;
    x=max(-1,min(1,surge/5));
    yaw=max(-1,min(1,yawRate/.25));
    bank=max(-1,min(1,roll));
    tilt=max(-1,min(1,pitch));
    shaft=max(-1,min(1,rpm/noEvent(if outboard>0 then 5900 else 1750)));
    rudder=max(-1,min(1,steering));
    reward=1-((surge-speed)/3)^2-((yawRate-turn)/.25)^2-.2*roll^2;
  end BoatTracking;

  model ShaftMotion "Integrate the last two shaft speeds on the rollout clock"
    input Real clockSeconds, priorClock, rpm, priorRpm, priorAngle, outboard, thrust;
    output Real speed, angle;
  protected
    Real direction;
  equation
    direction=noEvent(if thrust>0 then 1 elseif thrust<0 then -1 else 0);
    speed=noEvent(if outboard>0 then rpm*direction/1.92 else rpm);
    angle=priorAngle+(clockSeconds-priorClock)*(priorRpm+speed)*pi/60;
  end ShaftMotion;

  model GullTracking
    input Real climb, bank, speed, vertical, roll, rollRate, pitch, air;
    output Real bias, climbCmd, bankCmd, speedCmd, vz, angle, angularRate, elevation, airspeed;
  equation
    bias=1;
    climbCmd=climb;
    bankCmd=bank;
    speedCmd=(speed-13)/3;
    vz=max(-1,min(1,vertical/4));
    angle=max(-1,min(1,roll));
    angularRate=max(-1,min(1,rollRate));
    elevation=max(-1,min(1,pitch));
    airspeed=max(-1,min(1,(air-13)/4));
  end GullTracking;

  model GullScore
    input Real climb, bank, speed, vertical, roll, air, power;
    output Real reward;
  equation
    reward=1-((vertical-3*climb)/3)^2-(roll-.70*bank)^2-((air-speed)/5)^2-.0001*max(0,power);
  end GullScore;

  model SwimObservation "Pectoral and fluke policies share the same order of body features"
    input Real speed, turn, pitch, roll, forward, yawRate, elevation, bank, pitchRate, rollRate, phase;
    output Real bias, speedCmd, turnCmd, pitchCmd, rollCmd, surge, yaw, tilt, lean, q, p, strokeSin, strokeCos;
  equation
    bias=1;
    speedCmd=speed/4;
    turnCmd=turn;
    pitchCmd=pitch;
    rollCmd=roll;
    surge=max(-1,min(1,forward/4));
    yaw=max(-1,min(1,yawRate));
    tilt=max(-1,min(1,elevation));
    lean=max(-1,min(1,bank));
    q=max(-1,min(1,pitchRate));
    p=max(-1,min(1,rollRate));
    strokeSin=sin(phase);
    strokeCos=cos(phase);
  end SwimObservation;

  model SwimScore
    input Real speed, turn, pitch, roll, forward, yawRate, elevation, bank, power, whale;
    output Real reward;
  protected
    Real turnGain, pitchError, rollError, effort;
  equation
    turnGain=noEvent(if whale>0 then .3 else .4);
    pitchError=atan2(sin(pitch-elevation),cos(pitch-elevation));
    rollError=atan2(sin(roll-bank),cos(roll-bank));
    effort=noEvent(if whale>0 then .03*max(0,power)/420000 else .00002*max(0,power));
    reward=1-((speed-forward)/2)^2-(turnGain*turn-yawRate)^2-pitchError^2-rollError^2-effort;
  end SwimScore;

  model MantaTracking
    input Real east, north, currentE, currentN, heading;
    output Real speed;
  equation
    speed=(east-currentE)*cos(heading)+(north-currentN)*sin(heading);
  end MantaTracking;

  model WhaleTracking
    input Real oscillator, clockSeconds, pitch, tail;
    output Real phase, flex;
  equation
    phase=oscillator+2.4*clockSeconds;
    flex=tail-pitch;
  end WhaleTracking;

  model FinCommand
    input Real rate, sizeCommand;
    output Real cadence, amplitude;
  equation
    cadence=(1+rate)/2;
    amplitude=(1+sizeCommand)/2;
  end FinCommand;

  model PiccardStart
    input Real a,b,c,d,e,f,g,h,i;
    output Real surge,yaw,heave,heading,vx,vy,vz,currentE,currentN;
  equation
    surge=.75*(2*a-1);
    yaw=.3*(2*b-1);
    heave=.4*(2*c-1);
    heading=pi*(2*d-1);
    vx=.15*(2*e-1);
    vy=.15*(2*f-1);
    vz=.1*(2*g-1);
    currentE=.2*(2*h-1);
    currentN=.2*(2*i-1);
  end PiccardStart;

  model DroneStart
    input Real a,b,c,d,e,f,g;
    output Real forward,left,up,x,y,windE,windN;
  equation
    forward=1.6*(2*a-1);
    left=1.6*(2*b-1);
    up=.8*(2*c-1);
    x=-6+3*(2*d-1);
    y=3*(2*e-1);
    windE=3*(2*f-1);
    windN=3*(2*g-1);
  end DroneStart;

  model AcroStart
    input Real a,b,c,d,e,f,g,h,i;
    output Real x,y,altitude,targetX,targetY,targetZ,yaw,realPart,zPart,windE,windN;
  protected
    Real heading;
  equation
    x=-6+3*(2*a-1);
    y=3*(2*b-1);
    altitude=5;
    heading=pi*(2*c-1);
    targetX=x+1.5*(2*d-1);
    targetY=y+1.5*(2*e-1);
    targetZ=altitude+.8*(2*f-1);
    yaw=heading+.5*(2*g-1);
    realPart=cos(heading/2);
    zPart=sin(heading/2);
    windE=2*(2*h-1);
    windN=2*(2*i-1);
  end AcroStart;

  model BasinStart
    input Real a,b,c,d,e,f,g;
    output Real speed,turn,initialHeading,initialSurge,initialRpm,initialEast,initialNorth;
    output Real basinContact,generatorStart,tow,waveAmplitude,waveDirection;
  equation
    speed=.3+1.4*a;
    turn=.24*(2*b-1);
    initialHeading=.3*(2*c-1);
    initialSurge=.5+.6*d;
    initialRpm=300+200*e;
    initialEast=0;
    initialNorth=0;
    basinContact=1;
    generatorStart=-100000;
    tow=0;
    waveAmplitude=.015*f;
    waveDirection=pi*(2*g-1);
  end BasinStart;

  model BoatStart
    input Real a,b,c,d,e;
    output Real speed,turn,initialEast,initialNorth,initialHeading,windSpeed,windBearing,omitWake;
  equation
    speed=-1+5*a;
    turn=.18*(2*b-1);
    initialEast=-900;
    initialNorth=-200;
    initialHeading=pi*(2*c-1);
    windSpeed=2+8*d;
    windBearing=pi*(2*e-1);
    omitWake=1;
  end BoatStart;

  model SharkStart
    input Real a,b,c,d,e,f,g,h,i,j,k;
    output Real heading,forward,pitch,yaw,roll,trim,thrust,sharkTurn,sharkBank,currentE,currentN;
  equation
    heading=pi*(2*a-1);
    forward=1+2*b;
    pitch=.15*(2*c-1);
    yaw=pi*(2*d-1);
    roll=.12*(2*e-1);
    trim=.5*(2*f-1);
    thrust=g;
    sharkTurn=.85*(2*h-1);
    sharkBank=.75*(2*i-1);
    currentE=.35*(2*j-1);
    currentN=.35*(2*k-1);
  end SharkStart;

  model GullStart
    input Real a,b,c,d,e,f,g,h,i;
    output Real climb,bank,speed,windE,windN,heading,airspeed,vertical,phase;
  equation
    climb=2*a-1;
    bank=.8*(2*b-1);
    speed=11+4*c;
    windE=2*(2*d-1);
    windN=2*(2*e-1);
    heading=pi*(2*f-1);
    airspeed=12+2*g;
    vertical=2*h-1;
    phase=i*pi*2;
  end GullStart;

  model MantaStart
    input Real a,b,c,d,e,f,g,h;
    output Real heading,currentE,currentN,speed,turn,pitch,roll,east,north,phase;
  equation
    heading=pi*(2*a-1);
    currentE=.30*(2*b-1);
    currentN=.30*(2*c-1);
    speed=1+2.5*d;
    turn=.6*(2*e-1);
    pitch=.40*(2*f-1);
    roll=.5*(2*g-1);
    east=1.5*cos(heading);
    north=1.5*sin(heading);
    phase=6.28*h;
  end MantaStart;

  model WhaleStart
    input Real a,b,c,d,e,f,g,h,i;
    output Real yaw,speed,turn,pitch,roll,surge,phase,currentE,currentN;
  equation
    yaw=pi*(2*a-1);
    speed=1+2.5*b;
    turn=2*c-1;
    pitch=.35*(2*d-1);
    roll=.45*(2*e-1);
    surge=1.5+.8*f;
    phase=6.28*g;
    currentE=.3*(2*h-1);
    currentN=.3*(2*i-1);
  end WhaleStart;
end Training;
