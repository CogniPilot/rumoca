within Rumoca.FFT;
function realInverse "Real sequence of even length from its bins 0 to n/2, scaled by 1/n"
  input Real xr[:] "Real parts of X[k], k = 0, ..., n/2";
  input Real xi[size(xr, 1)] "Imaginary parts of X[k]; those of bins 0 and n/2 are ignored";
  output Real u[2*(size(xr, 1) - 1)] "x[j] = (1/n) sum_k X[k] exp(2 pi i j k/n), with X[n-k] = conj(X[k])";
protected
  Integer h = size(xr, 1) - 1;
  Integer n = 2*(size(xr, 1) - 1);
  Real wr[2*(size(xr, 1) - 1)];
  Real wi[2*(size(xr, 1) - 1)];
  Real zr[size(xr, 1) - 1];
  Real zi[size(xr, 1) - 1];
  Real fr[size(xr, 1) - 1];
  Real fi[size(xr, 1) - 1];
  Real sumr;
  Real sumi;
  Real difr;
  Real difi;
  Real gr;
  Real gi;
algorithm
  assert(h >= 1, "realInverse needs at least two bins");
  (wr, wi) := twiddles(n);
  // Undo the split of realForward: Z[k] = E[k] + i O[k], where
  // E[k] = (X[k] + conj(X[h-k]))/2 and O[k] = (X[k] - conj(X[h-k])) exp(2 pi i k/n)/2
  // are the transforms of the even and odd samples.
  // Bin 0 pairs with bin h, whose imaginary parts are taken as zero; the
  // root for k = 0 is 1. Kept out of the loop so the loop has no branch.
  zr[1] := 0.5*(xr[1] + xr[h + 1]);
  zi[1] := 0.5*(xr[1] - xr[h + 1]);
  for k in 1:h - 1 loop
    sumr := xr[k + 1] + xr[h - k + 1];
    sumi := xi[k + 1] - xi[h - k + 1];
    difr := xr[k + 1] - xr[h - k + 1];
    difi := xi[k + 1] + xi[h - k + 1];
    // g = dif * exp(+2 pi i k/n), the conjugate root
    gr := wr[k + 1]*difr + wi[k + 1]*difi;
    gi := wr[k + 1]*difi - wi[k + 1]*difr;
    // Z = E + i O = (sum + i g)/2
    zr[k + 1] := 0.5*(sumr - gi);
    zi[k + 1] := 0.5*(sumi + gr);
  end for;
  // The inverse transform is conj(forward(conj(Z)))/h. Root t of the
  // half-length transform is entry 2t of the table: the same value
  // twiddles(h) gives, since 2t/n and t/h round alike.
  (fr, fi) := transform(zr, -zi, wr, wi, 2);
  for j in 1:h loop
    u[2*j - 1] := fr[j]/h;
    u[2*j] := -fi[j]/h;
  end for;
  annotation(Documentation(info = "<html>
<p>The inverse of <a href=\"modelica://Rumoca.FFT.realForward\">realForward</a>:
<code>realInverse(realForward(u))</code> returns u to rounding. The spectrum
of a real sequence is conjugate-symmetric, so only bins 0 to n/2 are read and
the imaginary parts of bins 0 and n/2 are taken as zero.</p>
</html>"));
end realInverse;
