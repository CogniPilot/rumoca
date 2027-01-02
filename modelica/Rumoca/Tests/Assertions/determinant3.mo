within Rumoca.Tests.Assertions;
function determinant3 "Determinant of a 3x3 matrix"
  input Real A[3, 3];
  output Real determinant;
algorithm
  determinant := A[1, 1] * (A[2, 2] * A[3, 3] - A[2, 3] * A[3, 2])
    - A[1, 2] * (A[2, 1] * A[3, 3] - A[2, 3] * A[3, 1])
    + A[1, 3] * (A[2, 1] * A[3, 2] - A[2, 2] * A[3, 1]);
  annotation(Documentation(info="<html>
<p>Apply the explicit determinant formula to one 3 by 3 matrix. An identity matrix gives 1 and
swapping its first two rows gives −1, a useful orientation check.</p>
</html>"));
end determinant3;
