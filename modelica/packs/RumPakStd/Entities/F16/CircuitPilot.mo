within RumPakStd.Entities.F16;
model CircuitPilot "Sampled pilot for a runway departure, high pass and landing"
  input Real leg "Mission phase held by the controller between samples";
  input Real elapsed(unit="s") "Time in the current phase";
  input Real along(unit="m") "Distance past the landing threshold";
  input Real crossTrack(unit="m") "Right of the runway centreline";
  input Real altitude(unit="m") "Height relative to threshold";
  input Real height(unit="m") "Current terrain clearance";
  input Real speed(unit="m/s") "True airspeed";
  input Real course(unit="rad") "Heading clockwise from runway heading";
  input Real bank(unit="rad");
  input Real pitch(unit="rad");
  input Real gamma(unit="rad") "Flight path angle";
  input Real alpha(unit="rad");
  input Real mainLoad(unit="N");
  input Real pitchTrim(unit="rad");
  input Real powerTrim;
  input Real exercise "One for an airborne tracking episode";
  input Real bankRef(unit="rad"), gammaRef(unit="rad"), speedRef(unit="m/s");
  output Real nextLeg;
  output Real throttle;
  output Real roll(unit="rad");
  output Real elevator(unit="rad");
  output Real rudder(unit="rad");
  output Real gear;
  output Real brakes;
  output Real drag;
  output Real engineCutoff;
  output Real trimRate;
  output Real powerRate;
  output Real targetHeight(unit="m");
  output Real targetSpeed(unit="m/s");
  output Real targetBank(unit="rad");
  output Real targetPath(unit="rad");
protected
  Real outbound;
  Real turning;
  Real approaching;
  Real crossError;
  Real headingError;
  Real speedError;
  Real heightError;
  Real pathError;
  Real climb;
  Real level;
  Real courseError;
  Real turnRadius;
  Real flare;
  Real steering;
equation
  // Fly a left pattern twice. The first final is a high-speed pass.
  nextLeg=noEvent(if exercise>0.5 then 2 elseif leg<0.5 then (if elapsed>=17.5 then 1 else 0)
    elseif leg<1.5 then (if height>18 and mainLoad<100 then 2 else 1)
    elseif leg<2.5 then (if along>3800 and height>250 then 3 else 2)
    elseif leg<3.5 then (if cos(course)<-0.94 then 4 else 3)
    elseif leg<4.5 then (if along< -7100 then 5 else 4)
    elseif leg<5.5 then (if cos(course)>0.94 then 6 else 5)
    elseif leg<6.5 then (if along>2100 then 7 else 6)
    elseif leg<7.5 then (if speed<159 then 8 else 7)
    elseif leg<8.5 then (if cos(course)<-0.94 then 9 else 8)
    elseif leg<9.5 then (if along< -5600 and speed<156 then 10 else 9)
    elseif leg<10.5 then (if cos(course)>0.94 then 11 else 10)
    elseif leg<11.5 then (if mainLoad>3500 and height<4 then 12 else 11)
    elseif leg<12.5 then (if speed<0.65 then 13 else 12)
    else 13);
  turning=noEvent(if abs(leg-3)<0.5 or abs(leg-5)<0.5 or abs(leg-8)<0.5 or abs(leg-10)<0.5 then 1 else 0);
  outbound=noEvent(if abs(leg-4)<0.5 or abs(leg-9)<0.5 then 1 else 0);
  approaching=noEvent(if leg>10.5 then 1 else 0);
  turnRadius=1550;
  crossError=crossTrack+2*turnRadius*outbound;
  courseError=noEvent(if outbound>0.5 then atan2(-sin(course),-cos(course)) else atan2(sin(course),cos(course)));
  headingError=courseError+noEvent(if outbound>0.5 then -1 else 1)*atan2(crossError,
    max(220,(6.5-approaching*2)*speed));
  targetBank=noEvent(if exercise>0.5 then bankRef elseif turning>0.5 then -0.95 elseif leg<1.5 or leg>11.5 then 0 else
    min(0.75,max(-0.75,-0.42*speed*headingError/9.81)));
  roll=noEvent(min(0.26,max(-0.26,0.33*(bank-targetBank))));
  steering=noEvent(min(0.08,max(-0.08,0.6*courseError+0.005*crossTrack)));
  rudder=noEvent(if (leg<1.5 or leg>11.5) and mainLoad>5000 then steering else 0);
  gear=noEvent(if leg<1.5 or leg>10.5 then 1 else 0);
  brakes=noEvent(if leg<0.5 or leg>11.5 then 1 else 0);
  engineCutoff=noEvent(if leg>12.5 then 1 else 0);
  targetSpeed=noEvent(if exercise>0.5 then speedRef elseif leg<0.5 or leg>11.5 then 0 elseif leg<1.5 then 115
    elseif abs(leg-6)<0.5 then 377 elseif leg>10.5 then max(79,min(147,84-0.014*(along+1400))) else 148);
  speedError=targetSpeed-speed;
  throttle=noEvent(if leg<0.5 or leg>11.5 then 0 elseif leg<1.5 then 1
    elseif abs(leg-6)<0.5 then min(1,max(0,0.54+0.037*speedError))
    elseif abs(leg-7)<0.5 then 0 else min(0.92,max(0,0.29+powerTrim+0.022*speedError+0.14*abs(bank)+0.9*gamma)));
  powerRate=noEvent(if leg<1.5 or leg>11.5 or abs(leg-6.5)<1 then -powerTrim else
    if abs(powerTrim)>0.27 and powerTrim*speedError>0 then 0 else max(-0.04,min(0.04,0.003*speedError)));
  drag=noEvent(if abs(leg-7)<0.5 or (leg>10.5 and speedError< -9) or leg>11.5 then 1 else 0);
  targetHeight=noEvent(if leg<7.5 then 515 elseif leg<10.5 then 316 else max(2,16.2-0.052408*along));
  heightError=targetHeight-altitude;
  // Capture the glide path, then progressively ease the sink rate through the flare.
  flare=noEvent(min(1,max(0,(height-2.2)/12)));
  level=noEvent(if approaching>0.5 then -0.052408*speed else 0);
  climb=noEvent(if approaching>0.5 and height<14 then -0.65-2.6*flare
    else max(-17,min(27,level+0.34*heightError)));
  targetPath=noEvent(if exercise>0.5 then gammaRef else atan2(climb,max(100,speed)));
  pathError=gamma-targetPath;
  elevator=noEvent(if leg<0.5 then 0 elseif leg<1.5 then
      (if speed<82 then -0.012 else min(0.02,max(-0.19,1.12*(pitch-0.215))))
    elseif leg>11.5 then min(0.06,0.46*pitch-0.008)
    else min(0.22,max(-0.26,-0.01324+pitchTrim+(1.34-0.41*approaching)*pathError-0.055*bank*bank-0.10*gear)));
  trimRate=noEvent(if leg<1.5 or leg>11.5 then -pitchTrim else
    if abs(pitchTrim)>0.145 and pitchTrim*pathError>0 then 0 else min(0.044,max(-0.044,(0.46-0.16*approaching)*pathError)));
  annotation(Documentation(info="<html><p>Low-fidelity model for game purposes only.
  Unsuitable for flight training, operational planning, weapons evaluation, or real-world use.</p></html>"));
end CircuitPilot;
