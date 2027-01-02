within Rumoca.Marine;
package Hydrodynamics "Immersion and hydrodynamic load models"
  extends Modelica.Icons.Package;
  annotation(Documentation(info="<html>
<p>Start with
<a href=\"modelica://Rumoca.Marine.Hydrodynamics.ellipsoidWetFraction\">ellipsoidWetFraction</a>
for a smooth estimate of how much of a section is underwater. It gives a dimensionless
volume fraction. To turn that fraction into displaced volume, multiply by the full
volume represented by the section.</p>
</html>"));
end Hydrodynamics;
