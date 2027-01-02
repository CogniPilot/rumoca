within Rumoca.LieGroups.SO3.Quat;
function rotate "Rotate a 3-vector by a quaternion: v' = q @ v"
  input Real q[4] "Unit quaternion {w,x,y,z}";
  input Real v[3] "Input vector";
  output Real v_out[3] "Rotated vector";
protected
  Real R[3,3];
algorithm
  R := LieGroups.SO3.Quat.to_DCM(q);
  v_out := R * v;
  annotation(Documentation(info="<html>
<p>The input must be a unit quaternion in {w,x,y,z} order. With <code>s =
sqrt(0.5)</code>, rotating {1,0,0} by {s,0,0,s} gives {0,1,0} up to roundoff. Negating
all four quaternion entries gives the same rotation.</p>
</html>"));
end rotate;
