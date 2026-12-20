within Rumoca.FFT;
function complexForward "Forward complex DFT of any length"
  input Real re[:] "Real parts of the input";
  input Real im[size(re, 1)] "Imaginary parts of the input";
  output Real xr[size(re, 1)] "Real parts of X[k] = sum_j x[j] exp(-2 pi i j k/n)";
  output Real xi[size(re, 1)] "Imaginary parts of X[k]";
protected
  Real wr[size(re, 1)];
  Real wi[size(re, 1)];
algorithm
  (wr, wi) := twiddles(size(re, 1));
  (xr, xi) := transform(re, im, wr, wi, 1);
  annotation(Documentation(info = "<html>
<p>Unnormalized forward transform, indexed from zero in the formula and
from one in the arrays: <code>xr[k + 1] + i&middot;xi[k + 1]</code> is
X[k]. Lengths whose factors are 2, 3 and 5 are fastest.</p>
</html>"));
end complexForward;
