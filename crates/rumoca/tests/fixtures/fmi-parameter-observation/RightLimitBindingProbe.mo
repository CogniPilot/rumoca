model RightLimitBindingProbe
  function checkedGain
    input Real calibration;
    output Real gain;
  algorithm
    assert(calibration > 0, "Calibration must be positive");
    gain := sqrt(calibration);
  end checkedGain;
  parameter Real calibration = 4 annotation(Evaluate=false);
  final parameter Real gain = checkedGain(calibration);
  Real x(start=0, fixed=true);
  output Real exposedGain = gain;
  discrete output Real sampledValue(start=0, fixed=true);
  discrete output Boolean wentPast(start=false, fixed=true);
equation
  der(x) = gain;
  when time >= 0.02 then
    sampledValue = gain;
  end when;
  when x > 0.03 then
    wentPast = true;
  end when;
end RightLimitBindingProbe;
