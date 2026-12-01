model BooleanControl
  function pressure
    input Boolean active;
    input Real speed;
    input Real coefficients[3];
    output Real result;
  algorithm
    assert(speed < 10, "speed exceeded range");
    result := if active then sum(coefficients .* {speed,speed^2,speed^3}) else speed;
    annotation(Inline=false);
  end pressure;
  constant Boolean fixedOff = false;
  parameter Boolean editable = false annotation(Evaluate=false);
  input Boolean enabled(start=false);
  input Real speed(start=2);
  Real position(start=0,fixed=true);
  output Real fixedPressure = pressure(fixedOff,speed,{2,3,4});
  output Real editablePressure = pressure(editable,speed,{2,3,4});
  output Real livePressure = pressure(enabled,speed,{2,3,4});
equation
  der(position) = fixedPressure;
end BooleanControl;
