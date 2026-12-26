within RumPakStd.Entities.F16;
model StabilityAugmentation "Rate damping and pitch stability for piloted simulation"
  parameter Real trimAlpha(unit="rad")=0.036910941872082575 "Angle of attack at the nominal 502 ft/s trim";
  parameter Real initialAlpha(unit="rad")=0;
  parameter Real alphaGain=0.5;
  parameter Real pitchRateGain(unit="s")=0.25;
  parameter Real rollRateGain(unit="s")=0.07;
  parameter Real yawRateGain(unit="s")=0.30;
  input Real enable(min=0,max=1) "Pilot's SAS switch";
  input Real airspeed(unit="m/s");
  input Real wheelLoad(unit="N");
  input Real alpha(unit="rad");
  input Real bodyRate[3](each unit="rad/s") "Roll, pitch, yaw";
  input Real pilot[3](each unit="rad") "Aileron, elevator, rudder commands";
  output Real command[3](each unit="rad");
  output Real authority(min=0,max=1,start=0,fixed=true);
protected
  Real filteredAlpha(unit="rad",start=initialAlpha,fixed=true);
  Real filteredYawRate(unit="rad/s",start=0,fixed=true);
  Real feedback[3](each unit="rad");
  Real available;
  final parameter Real angleLimit[3](each unit="rad")=radiansPerDegree*{21.5,25,30};
  final parameter Real feedbackLimit[3](each unit="rad")=radiansPerDegree*{8,12,10};
equation
  der(filteredAlpha)=(alpha-filteredAlpha)/0.1;
  der(filteredYawRate)=(bodyRate[3]-filteredYawRate)/1.0;
  feedback={rollRateGain*bodyRate[1],
    alphaGain*(filteredAlpha-trimAlpha)+pitchRateGain*bodyRate[2],
    yawRateGain*(bodyRate[3]-filteredYawRate)};
  available=noEvent(min(max((airspeed-45)/40,0),1)*min(max(1-wheelLoad/4000,0),1));
  der(authority)=(enable*available-authority)/0.25;
  for i in 1:3 loop
    command[i]=noEvent(min(angleLimit[i],max(-angleLimit[i],pilot[i]+authority*
      min(feedbackLimit[i],max(-feedbackLimit[i],feedback[i])))));
  end for;
  annotation(Documentation(info="<html><p>Pitch feedback follows Stevens, Lewis, and Johnson,
  <i>Aircraft Control and Simulation</i>, third edition, Example 4.4-1. The roll damper and
  yaw-rate washout follow Example 4.4-3. The lateral gains are tuned for the simulated
  nominal flight condition. The feedback fades in with airspeed and fades out under wheel load.
  Pilot inputs are surface commands with limited feedback added.</p></html>"));
end StabilityAugmentation;
