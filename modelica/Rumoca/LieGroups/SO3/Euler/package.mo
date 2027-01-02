within Rumoca.LieGroups.SO3;
package Euler "Generic Euler-angle operations for every valid three-axis sequence"
  type Axis = enumeration(x, y, z);
  annotation(Documentation(info="<html>
<p>Pass three angles in radians in the same order as the selected axes. The default
<code>bodyFixed = true</code> applies successive rotations about moving axes. For
predefined body-fixed and space-fixed sequences, see
<a href=\"modelica://Rumoca.LieGroups.SO3.EulerSequences\">EulerSequences</a>.</p>
</html>"));
end Euler;
