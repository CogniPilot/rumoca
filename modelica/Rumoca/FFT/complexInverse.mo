within Rumoca.FFT;
function complexInverse "Inverse complex DFT of any length, scaled by 1/n"
  input Real re[:] "Real parts of the spectrum X[k]";
  input Real im[size(re, 1)] "Imaginary parts of X[k]";
  output Real xr[size(re, 1)] "Real parts of x[j] = (1/n) sum_k X[k] exp(2 pi i j k/n)";
  output Real xi[size(re, 1)] "Imaginary parts of x[j]";
protected
  Integer n = size(re, 1);
  Real fr[size(re, 1)];
  Real fi[size(re, 1)];
algorithm
  // conj(forward(conj(X)))/n is the inverse transform.
  (fr, fi) := complexForward(re, -im);
  xr := fr/n;
  xi := -fi/n;
  annotation(Documentation(info = "<html>
<p>The inverse of <a href=\"modelica://Rumoca.FFT.complexForward\">complexForward</a>:
<code>complexInverse(complexForward(x))</code> returns x to rounding.</p>
</html>"));
end complexInverse;
