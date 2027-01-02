within Rumoca.LieGroups;
package SO2 "Special Orthogonal Group SO(2) — 2D rotations, parameterized by angle theta"
  annotation(Documentation(info="<html>
<p>Positive angles in radians turn the first axis toward the second. Applying
<a href=\"modelica://Rumoca.LieGroups.SO2.rotate\">rotate</a> to {1,0} with an angle of
&pi;/2 gives {0,1} up to roundoff.
<a href=\"modelica://Rumoca.LieGroups.SO2.product\">product</a> adds angles without
wrapping the result.</p>
</html>"));
end SO2;
