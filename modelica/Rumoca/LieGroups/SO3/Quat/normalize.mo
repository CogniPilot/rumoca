within Rumoca.LieGroups.SO3.Quat;
function normalize "Normalize quaternion to unit length"
  input Real q[4];
  output Real q_n[4];
protected
  Real n;
  constant Real tolerance = 1.0e-12;
algorithm
  n := sqrt(q[1]^2 + q[2]^2 + q[3]^2 + q[4]^2);
  // Keep the zero-input fallback total so generated-code evaluators do not
  // divide by zero while constructing inactive branches.
  q_n := if n > tolerance then q / n else {1.0, 0.0, 0.0, 0.0};
  annotation(Documentation(info="<html>
<p>For a quaternion in scalar-first order, divide all components by the Euclidean norm.
For example, <code>{0,0,0,2}</code> becomes <code>{0,0,0,1}</code>. If the norm is at
most 1e-12 the function returns the identity <code>{1,0,0,0}</code>. Check the input
norm separately when missing or near-zero data should be rejected.</p>
</html>"));
end normalize;
