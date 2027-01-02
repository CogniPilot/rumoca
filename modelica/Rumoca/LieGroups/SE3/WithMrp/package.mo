within Rumoca.LieGroups.SE3;
package WithMrp
  extends LieGroups.SE3.Generic(
    redeclare package Rotation = LieGroups.SO3.Representations.Mrp);
  annotation(Documentation(info="<html>
<p>Here <code>rotation.r</code> stores modified Rodrigues parameters. A pose with no
rotation has three zeros in that field. The last three entries of an exponential-map
input are rotation-vector coordinates, so convert them with the map before storing the
pose.</p>
</html>"));
end WithMrp;
