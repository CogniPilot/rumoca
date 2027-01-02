within Rumoca.Avionics.Radio;
function centeredPwmToUnit "Map centered PWM microseconds to [-1, 1]"
  input Real pwm_us;
  output Real command;
algorithm
  command := MathUtilities.clip((pwm_us - 1500.0) / 500.0, -1.0, 1.0);
  annotation(Inline = true,
    Documentation(info="<html>
<p>A pulse width of 1500 microseconds maps to zero. A width of 1250 gives −0.5. Values outside
1000 to 2000 microseconds saturate at −1 or 1.</p>
</html>"));
end centeredPwmToUnit;
