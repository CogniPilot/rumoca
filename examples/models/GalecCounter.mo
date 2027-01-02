model GalecCounter
  constant Real samplePeriod = 0.001;
  parameter Real gain = 2.0;
  discrete Integer count(start = 0);
  discrete output Real y(start = 0.0);
equation
  when sample(0.0, samplePeriod) then
    count = pre(count) + 1;
    y = gain * count;
  end when;
  annotation(Documentation(info="<html><p>The first sample is at zero seconds. Each millisecond the count advances and the output y uses the new count. At 3 ms, the default gain of two gives y equal to eight.</p></html>"));
end GalecCounter;
