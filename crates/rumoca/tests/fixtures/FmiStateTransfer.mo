model FmiStateTransfer
  input Real command(start=0);
  output Real x(start=0, fixed=true);
  output Real held(start=-1, fixed=true);
  output Real count(start=0, fixed=true);
equation
  der(x) = command - x;
  when sample(0.125, 0.125) then
    held = x;
    count = pre(count) + 1;
  end when;
end FmiStateTransfer;
