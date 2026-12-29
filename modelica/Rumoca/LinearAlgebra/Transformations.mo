// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
package Transformations "Elementary transformations for matrix factorizations"

  function jacobiRotation "Orthogonalize two columns using their two by two Gram matrix"
    input Real alpha "First squared column norm";
    input Real beta "Second squared column norm";
    input Real gamma "Inner product of the columns";
    output Real rotation[2] "Cosine and sine for rotatePair";
  protected
    Real gap = beta - alpha;
    Real magnitude = if abs(gap) > abs(gamma) then abs(gap) else abs(gamma);
    Real scale = if magnitude > 0 then magnitude else 1.0;
    Real d = gap / scale;
    Real e = 2.0 * (gamma / scale);
    Real radius = sqrt(d*d + e*e);
    Real tangent = if gamma == 0 then 0.0 else if gap == 0 then 1.0
                   else e / (if d < 0 then d - radius else d + radius);
    Real cosine = 1.0 / sqrt(1.0 + tangent*tangent);
  algorithm
    rotation := {cosine, cosine*tangent};
  end jacobiRotation;

  function rotatePair "Apply one plane rotation to a pair of entries"
    input Real pair[2];
    input Real rotation[2] "Cosine and sine";
    output Real rotated[2];
  algorithm
    rotated := {rotation[1]*pair[1] - rotation[2]*pair[2],
                rotation[2]*pair[1] + rotation[1]*pair[2]};
  end rotatePair;

  function householder "Construct a reflection axis from a column's leading entry and squared norm"
    input Real leading;
    input Real squaredNorm;
    output Real axis[2] "Signed increment to the first entry and length before normalization";
  protected
    Real length = sqrt(squaredNorm);
  algorithm
    axis := {if leading >= 0 then length else -length,
             sqrt(2.0 * (squaredNorm + abs(leading)*length))};
  end householder;

  function eliminate "Update one entry by a multiple of a pivot entry"
    input Real value;
    input Real multiplier;
    input Real pivot;
    output Real updated;
  algorithm
    updated := value - multiplier * pivot;
  end eliminate;

  annotation(Documentation(info = "<html>
<p>Use the same plane rotation for the two columns and the corresponding
columns of the right singular vectors. Orthogonal columns stay unchanged.
Otherwise equal squared norms select a 45 degree rotation.</p>
<p>For a Householder reflection add the signed increment to the leading
entry, then divide the column by the returned length. A zero length
means the column is zero and requires no reflection.</p>
</html>"));
end Transformations;
