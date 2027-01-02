within Rumoca.LieGroups;
package SE3 "Special Euclidean Group SE(3) — 3D rigid body motions"
  annotation(Documentation(info="<html>
<p>A rigid pose combines translation and rotation. When poses compose, the left rotation
acts on the right translation before addition. Use
<a href=\"modelica://Rumoca.LieGroups.SE3.Quat\">Quat</a> for a seven-entry array or
<a href=\"modelica://Rumoca.LieGroups.SE3.Generic\">Generic</a> for a record with
replaceable orientation storage.</p>
</html>"));
end SE3;
