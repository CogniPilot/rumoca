within Rumoca.LieGroups.SE23;
package WithDcm
  extends LieGroups.SE23.Generic(
    redeclare package Rotation = LieGroups.SO3.Representations.Dcm);
  annotation(Documentation(info="<html>
<p>Use the same <code>rotation.R</code> for the position and velocity parts of a product.
When inspecting the 5 by 5 matrix, read velocity from column 4 and position from
column 5, even though the record declares position first.</p>
</html>"));
end WithDcm;
