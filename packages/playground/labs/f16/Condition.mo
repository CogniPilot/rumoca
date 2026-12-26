model Condition "Level flight or instantaneous pitch-rate trim"
  parameter Real airspeed(unit="m/s") = 153.0096;
  parameter Real altitude(unit="m") = 0;
  parameter Real pitchRate(unit="rad/s") = 0;
  parameter Real centreOfGravity = 0.35 "Fraction of chord";
  Trim trim(airspeed=airspeed, altitude=altitude, eulerRate={0,pitchRate,0},
      airframe(centreOfGravity=centreOfGravity));
  output Real operatingState[16] = trim.state;
  output Real operatingInput[4] = trim.controls;
  output Real stateRate[16] = trim.stateRate;
  output Real controlMargin[4] = trim.controlMargin;
  annotation(experiment(StopTime=0.1, Interval=0.05));
end Condition;
