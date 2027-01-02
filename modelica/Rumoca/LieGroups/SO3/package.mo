within Rumoca.LieGroups;
package SO3 "Special Orthogonal Group SO(3) — 3D rotations"
  annotation(Documentation(info="<html>
<p>A three-dimensional rotation changes direction while preserving length. Use
<a href=\"modelica://Rumoca.LieGroups.SO3.Quat\">Quat</a> for scalar-first unit
quaternions or <a href=\"modelica://Rumoca.LieGroups.SO3.Dcm\">Dcm</a> for rotation
matrices. A positive quarter-turn about z sends {1,0,0} to {0,1,0}.</p>
<p>For a model that can change orientation storage, see
<a href=\"modelica://Rumoca.LieGroups.SO3.Representations\">Representations</a>. For
local increments around a base orientation, see
<a href=\"modelica://Rumoca.LieGroups.SO3.Charts\">Charts</a>. The order and scale of
local coordinates can differ from those of the stored angles.</p>
</html>"));
end SO3;
