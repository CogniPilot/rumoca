within RumPakStd.Entities.F16;
model Autopilot "Heading and altitude hold for piloted simulation"
  parameter Real idleElevator(unit="rad")=-0.7588*radiansPerDegree;
  parameter Real initialHeading(unit="rad")=0;
  parameter Real initialAltitude(unit="m")=0;
  input Real enable;
  input Real state[16];
  input Real climbRate(unit="m/s");
  input Real heightAboveGround(unit="m");
  input Real pilot[3];
  output Real command[3];
  output Real engaged;
protected
  Boolean tracking=enable>0.5 and state[1]>90 and heightAboveGround>120 and abs(state[4])<0.65
    and abs(state[5])<0.4 and abs(pilot[1])+abs(pilot[2]-idleElevator)+abs(pilot[3])<0.03;
  Real headingTarget(unit="rad",start=initialHeading,fixed=true);
  Real altitudeTarget(unit="m",start=initialAltitude,fixed=true);
  Real elevatorBias(unit="rad",start=0,fixed=true);
  Real headingError=atan2(sin(headingTarget-state[6]),cos(headingTarget-state[6]));
  Real altitudeError(unit="m")=altitudeTarget-state[12];
  Real bankTarget=noEvent(min(0.35,max(-0.35,1.8*headingError)));
  Real climbTarget=noEvent(min(8,max(-8,0.14*altitudeError)));
  Real pathError=atan2(climbTarget-climbRate,max(90,state[1]));
equation
  der(headingTarget)=if tracking then 0 else -25*headingError;
  der(altitudeTarget)=if tracking then 0 else 25*(state[12]-altitudeTarget);
  der(elevatorBias)=noEvent(if not tracking then -5*elevatorBias
    elseif abs(elevatorBias)<0.06 or elevatorBias*altitudeError<0 then 0.00018*altitudeError else 0);
  engaged=if tracking then 1 else 0;
  command=if tracking then {pilot[1]-0.35*(bankTarget-state[4]),
    pilot[2]-0.95*pathError-elevatorBias,pilot[3]} else pilot;
end Autopilot;
