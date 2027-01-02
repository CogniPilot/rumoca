within Rumoca.MathUtilities;
function clip "Clamp a scalar to a closed interval"
  input Real value "Value to clamp";
  input Real lower "Lower interval bound";
  input Real upper "Upper interval bound";
  output Real result "Clamped value";
algorithm
  result := min(max(value, lower), upper);
  annotation(Inline = true,
    Documentation(info="<html>
<p>Supply ordered bounds in the same units as the sample. Values at either endpoint pass
through unchanged. For example, <code>Rumoca.MathUtilities.clip(5, -2, 2)</code>
returns 2.</p>
</html>"));
end clip;
