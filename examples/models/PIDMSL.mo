model PIDMSL
  import Modelica.Blocks.Continuous.PID;
  Real x(start = 0);
  PID pid(k = 10, Ti = 1, Td = 0.1);
equation
  pid.u = 1 - x;
  der(x) = x + pid.y;
  annotation(Documentation(info="<html><p>A PID block acts on the difference between a unit reference and x. Compare x with the controller output pid.y. The integral and derivative times are 1 s and 0.1 s. Requires the Modelica Standard Library.</p></html>"));
end PIDMSL;
