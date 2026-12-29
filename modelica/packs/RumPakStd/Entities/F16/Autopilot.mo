within RumPakStd.Entities.F16;
model Autopilot "Heading and altitude hold for piloted simulation"
  parameter Real idleElevator(unit="rad")=-0.7588*radiansPerDegree;
  parameter Real initialHeading(unit="rad")=0;
  parameter Real initialAltitude(unit="m")=0;
  parameter Boolean smoothOverride=false "Filter brief manual override transients" annotation(Evaluate=true);
  input Real enable "Coupled simulation hold";
  input Real holdHeading=0;
  input Real holdAltitude=0;
  input Real airspeed(unit="m/s");
  input Real bank(unit="rad"),pitch(unit="rad"),heading(unit="rad");
  input Real altitude(unit="m");
  input Real climbRate(unit="m/s");
  input Real heightAboveGround(unit="m");
  input Real pilot[3];
  output Real command[3];
  output Real engaged;
  output Real headingEngaged;
  output Real altitudeEngaged;
protected
  Real deflection(unit="rad")=abs(pilot[1])+abs(pilot[2]-idleElevator)+abs(pilot[3]);
  Real pilotEffort(unit="rad",start=0,fixed=smoothOverride);
  Real available=if airspeed>90 and heightAboveGround>120 and abs(bank)<0.65
    and abs(pitch)<0.4 and pilotEffort<0.03 then 1 else 0;
  Real headingTarget(unit="rad",start=initialHeading,fixed=true);
  Real altitudeTarget(unit="m",start=initialAltitude,fixed=true);
  Real elevatorBias(unit="rad",start=0,fixed=true);
  Real headingError=atan2(sin(headingTarget-heading),cos(headingTarget-heading));
  Real altitudeError(unit="m")=altitudeTarget-altitude;
  Real bankTarget=noEvent(min(0.35,max(-0.35,1.8*headingError)));
  Real climbTarget=noEvent(min(8,max(-8,0.14*altitudeError)));
  Real pathError=atan2(climbTarget-climbRate,max(90,airspeed));
equation
  if smoothOverride then
    der(pilotEffort)=(deflection-pilotEffort)/0.04;
  else
    pilotEffort=deflection;
  end if;
  der(headingTarget)=if headingEngaged>0 then 0 else -25*headingError;
  der(altitudeTarget)=if altitudeEngaged>0 then 0 else 25*(altitude-altitudeTarget);
  der(elevatorBias)=noEvent(if altitudeEngaged<=0 then -5*elevatorBias
    elseif abs(elevatorBias)<0.06 or elevatorBias*altitudeError<0 then 0.00018*altitudeError else 0);
  headingEngaged=if enable>0.5 or holdHeading>0.5 then available else 0;
  altitudeEngaged=if enable>0.5 or holdAltitude>0.5 then available else 0;
  engaged=max(headingEngaged,altitudeEngaged);
  command={if headingEngaged>0 then pilot[1]-0.35*(bankTarget-bank) else pilot[1],
    if altitudeEngaged>0 then pilot[2]-0.95*pathError-elevatorBias else pilot[2],pilot[3]};
end Autopilot;
