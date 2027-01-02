within Rumoca.Avionics;
package Radio "Pilot radio channel schedules, pulse widths and switch decoding"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.Avionics.Radio.activeScheduleRow\">activeScheduleRow</a> to
select a row by time in seconds. Choose the conversion for each channel. A pulse width of 1500
microseconds gives zero with
<a href=\"modelica://Rumoca.Avionics.Radio.centeredPwmToUnit\">centeredPwmToUnit</a> and 0.5
with <a href=\"modelica://Rumoca.Avionics.Radio.throttlePwmToUnit\">throttlePwmToUnit</a>.</p>
</html>"));
end Radio;
