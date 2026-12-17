model FmiRetainedStateTransfer
  input Real command(start=0);
  output Real x(start=0, fixed=true);
  output Real held(start=-1, fixed=true);
  output Real count(start=0, fixed=true);
  output Real voltage;
  Real v[3];
  Real conductance;
equation
  conductance = 2 + x*x;
  command - v[1] + (v[2] - v[1])*conductance = v[1] - x;
  (v[1] - v[2])*conductance + (v[3] - v[2])*conductance = v[2];
  (v[2] - v[3])*conductance = v[3];
  voltage = v[1];
  der(x) = command - x + 0.05*voltage;
  when sample(0.125, 0.125) then
    held = x;
    count = pre(count) + 1;
  end when;
end FmiRetainedStateTransfer;
