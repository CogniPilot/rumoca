model Gain
  input Real scale = Lib.Source.defaultGain;
  output Real y;
equation
  y = scale * time;
end Gain;
