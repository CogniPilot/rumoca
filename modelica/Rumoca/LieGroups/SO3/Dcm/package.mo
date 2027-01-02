within Rumoca.LieGroups.SO3;
package Dcm "SO(3) Direction Cosine Matrix parameterization"
  annotation(Documentation(info="<html>
<p>Supply orthonormal 3 by 3 matrices with determinant +1. The product <code>R1*R2</code>
applies the right-hand rotation first to a column vector.
<a href=\"modelica://Rumoca.LieGroups.SO3.Dcm.inverse\">inverse</a> uses the transpose,
so it relies on orthonormality.</p>
</html>"));
end Dcm;
