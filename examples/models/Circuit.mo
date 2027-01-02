package Circuit

connector Pin
  Real v "voltage";
  flow Real i "current";
  annotation(Documentation(info="<html><p>Connections share a voltage in volts. Current in amperes is positive into the component, so the connected flow variables sum to zero.</p></html>"));
end Pin;

model TwoPin
  Pin p, n;
  Real v;
  Real i;
equation
  v = p.v - n.v;
  i = p.i;
  p.i + n.i = 0;
  annotation(Documentation(info="<html><p>Base equations for a two-terminal element. Voltage v is measured from p to n and current i enters p. A derived component supplies the relation between them.</p></html>"));
end TwoPin;

model Ground
  Pin p;
equation
  p.v = 0;
  annotation(Documentation(info="<html><p>Set the reference voltage to zero. Connect this pin to the return side of the source in Test.</p></html>"));
end Ground;

model VoltageSource
  extends TwoPin;
  parameter Real V = 5.0 "V";
equation
  v = V;
  annotation(Documentation(info="<html><p>Hold the voltage from p to n at V volts regardless of the current that the connected circuit draws.</p></html>"));
end VoltageSource;

model Resistor
  extends TwoPin;
  parameter Real R = 2.5 "Resistance";
equation
  v = R*i;
  annotation(Documentation(info="<html><p>An ideal resistor with resistance R in ohms. Raising R increases the charging time in Test.</p></html>"));
end Resistor;

model Capacitor
  extends TwoPin;
  parameter Real C = 1e-2 "Capacitance";
equation
  i = C*der(v);
  annotation(Documentation(info="<html><p>A capacitance C in farads relates current to the rate of voltage change. In Test, monitor v in volts while the capacitor charges.</p></html>"));
end Capacitor;

model Test
  VoltageSource src;
  Ground gnd;
  Resistor res;
  Capacitor cap;
equation
  connect(src.p, res.p);
  connect(res.n, cap.p);
  connect(cap.n, src.n);
  connect(src.n, gnd.p);
  annotation(Documentation(info="<html><p>Charge a capacitor from a 5 V supply through 2.5 ohms. With 0.01 F, the time constant is 0.025 s. Starting from zero volts, cap.v reaches about 4.908 V after four time constants.</p></html>"));
end Test;

  annotation(Documentation(info="<html><p>Connect a DC source, resistor and capacitor with electrical pins. Run Circuit.Test and plot cap.v to see the capacitor charge toward 5 V.</p></html>"));
end Circuit;
