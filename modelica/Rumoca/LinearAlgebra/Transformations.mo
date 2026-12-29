// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
package Transformations "Elementary transformations for matrix factorizations"

  function rankThreshold "Absolute cutoff for a matrix of the supplied shape and scale"
    input Real rows;
    input Real columns;
    input Real epsilon;
    input Real scale;
    output Real cutoff;
  algorithm
    cutoff := max(rows, columns)*epsilon*scale;
  end rankThreshold;

  function lowLine "A nonzero line smaller than half the precision of a binary64 column"
    input Real magnitude;
    input Real whole;
    output Boolean low;
  algorithm
    low := magnitude > 0.0 and magnitude <= 1.4901161193847656e-8*whole;
  end lowLine;

  function lineScale "Scale a low line by an exact power of two without exceeding the error bound"
    input Real own "Maximum of the line magnitude and its rounding error in rounding units";
    input Real whole "Largest column norm";
    input Boolean row "Raise rows, reduce the relative cutoff for columns";
    output Real factor;
  protected
    Real ratio = if row then whole/own else own/whole;
    Real estimate = 2.0^min(1023.0, floor(log(ratio)/log(2.0)));
    // At powers of two the logarithm can round to an adjacent exponent.
    Real lower = if estimate > ratio then estimate/2.0
                 else if 2.0*estimate <= ratio then 2.0*estimate else estimate;
  algorithm
    factor := if row or lower == ratio then lower else 2.0*lower;
  end lineScale;

  function remainderFloor "Treat remainders within one part per million as equal pivots"
    input Real largest;
    output Real lower;
  algorithm
    lower := largest*(1.0 - 1e-6);
  end remainderFloor;

  function scaleEntry "Apply a row weight or column share to one coefficient"
    input Real value;
    input Real weight;
    output Real scaled;
  algorithm
    scaled := value*weight;
  end scaleEntry;

  function finite "True for finite binary64 entries, including subnormal values"
    input Real value;
    output Boolean valid;
  algorithm
    valid := abs(value) <= 1.7976931348623157e308;
  end finite;

  function preferPivot "Prefer a nonzero entry with greater magnitude, breaking ties on the diagonal"
    input Real candidate;
    input Real current;
    input Boolean preferTie = false;
    output Boolean replace;
  algorithm
    replace := abs(candidate) > abs(current) or
               (preferTie and candidate <> 0 and abs(candidate) == abs(current));
  end preferPivot;

  function normalize "Scale one entry by a nonzero pivot or norm"
    input Real value;
    input Real divisor;
    output Real scaled;
  algorithm
    scaled := value / divisor;
  end normalize;

  function multiplier "LU multiplier, including pivots whose reciprocal overflows"
    input Real entry;
    input Real diagonal;
    output Real result;
  algorithm
    result := if abs(diagonal) < 2.2250738585072014e-308 then entry / diagonal
              else entry * (1.0 / diagonal);
  end multiplier;

  function addEntry "Accumulate an unscaled contribution to an entry"
    input Real value;
    input Real contribution;
    output Real updated;
  algorithm
    updated := value+contribution;
  end addEntry;

  function difference "Form one entry of a residual or its tangent"
    input Real target;
    input Real value;
    output Real residual;
  algorithm
    residual := target-value;
  end difference;

  function accumulate "Extend an inner product or a matrix-vector product"
    input Real partialSum;
    input Real x;
    input Real y;
    output Real updated;
  algorithm
    updated := partialSum + x*y;
  end accumulate;

  function finishDot "Combine the eight accumulators in the conditioning kernel's reduction order"
    input Real partialSums[8];
    output Real value;
  algorithm
    value := 0.0;
    for i in 1:4 loop
      value := value + (partialSums[i] + partialSums[i + 4]);
    end for;
  end finishDot;

  function extendNorm "Extend a Euclidean norm without squaring an unscaled entry"
    input Real length;
    input Real value;
    output Real result;
  protected
    Real scale = max(abs(value), length);
    Real small = min(abs(value), length);
    Real ratio = if scale > 0 then small/scale else 0.0;
  algorithm
    result := scale*sqrt(1.0 + ratio*ratio);
  end extendNorm;

  function gramStep "Extend the symmetric Gram matrix of a scaled column pair"
    input Real gram[3];
    input Real pair[2];
    input Real scale;
    output Real updated[3];
  protected
    Real x = pair[1] / scale;
    Real y = pair[2] / scale;
  algorithm
    updated := {gram[1] + x*x, gram[2] + y*y, gram[3] + x*y};
  end gramStep;

  function jacobiRotation "Orthogonalize two columns using their two by two Gram matrix"
    input Real alpha "First squared column norm";
    input Real beta "Second squared column norm";
    input Real gamma "Inner product of the columns";
    input Real tolerance = 0.0 "Relative orthogonality tolerance";
    output Real rotation[2] "Cosine and sine for rotatePair";
  protected
    Real gap = beta - alpha;
    Real magnitude = if abs(gap) > abs(gamma) then abs(gap) else abs(gamma);
    Real scale = if magnitude > 0 then magnitude else 1.0;
    Real d = gap / scale;
    Real e = 2.0 * (gamma / scale);
    Real radius = sqrt(d*d + e*e);
    Real tangent = if abs(gamma) <= tolerance*sqrt(alpha)*sqrt(beta) then 0.0
                   else if gap == 0 then 1.0
                   else e / (if d < 0 then d - radius else d + radius);
    Real cosine = 1.0 / sqrt(1.0 + tangent*tangent);
  algorithm
    // A subnormal sine can flip the last bit of a null column forever.
    rotation := if abs(cosine*tangent) < 2.2250738585072014e-308
                then {1.0, 0.0} else {cosine, cosine*tangent};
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

  function reflector "Coefficient and orientation of a signed Householder reflection"
    input Real increment;
    input Real projection;
    output Real coefficients[2];
  protected
    Real orientation = if increment > 0 then -1.0 else 1.0;
  algorithm
    coefficients := {projection*(orientation*(-2.0)), orientation};
  end reflector;

  function reflect "Apply the signed reflection to one row of the target column"
    input Real value;
    input Real coordinate;
    input Real coefficients[2];
    output Real updated;
  algorithm
    updated := coefficients[1]*coordinate + coefficients[2]*value;
  end reflect;

  function inverseWeight "Truncated pseudo-inverse action on a projected right-hand side"
    input Real projection;
    input Real singularValue;
    input Real cutoff;
    output Real weight;
  algorithm
    weight := if singularValue > cutoff then projection/singularValue else 0.0;
  end inverseWeight;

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
