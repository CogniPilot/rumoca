within Rumoca.Avionics.Radio;
function throttlePwmToUnit "Map throttle PWM microseconds to [0, 1]"
  input Real pwm_us;
  output Real command;
algorithm
  command := MathUtilities.clip((pwm_us - 1000.0) / 1000.0, 0.0, 1.0);
  annotation(Inline = true,
    Documentation(info="<html>
<p>The output is a dimensionless fraction. A pulse width of 1500 microseconds gives 0.5 here
and zero in
<a href=\"modelica://Rumoca.Avionics.Radio.centeredPwmToUnit\">centeredPwmToUnit</a>. Values
outside the nominal range clamp to 0 or 1.</p>
</html>"));
end throttlePwmToUnit;
