within Rumoca.FFT;
function realForward "Forward DFT of a real sequence of even length, bins 0 to n/2"
  input Real u[:] "Real samples; size(u, 1) must be even";
  output Real xr[div(size(u, 1), 2) + 1] "Real parts of X[k], k = 0, ..., n/2";
  output Real xi[div(size(u, 1), 2) + 1] "Imaginary parts of X[k]";
protected
  Integer n = size(u, 1);
  Integer h = div(size(u, 1), 2);
  Real wr[size(u, 1)];
  Real wi[size(u, 1)];
  Real zr[div(size(u, 1), 2)];
  Real zi[div(size(u, 1), 2)];
  Real fr[div(size(u, 1), 2)];
  Real fi[div(size(u, 1), 2)];
  Real sumr;
  Real sumi;
  Real difr;
  Real difi;
  Real gr;
  Real gi;
algorithm
  assert(n > 0 and mod(n, 2) == 0, "realForward needs a positive even number of samples");
  (wr, wi) := twiddles(n);
  // Pack even samples as real parts and odd samples as imaginary parts and
  // transform at half length. Root t of that transform is entry 2t here.
  for k in 1:h loop
    zr[k] := u[2*k - 1];
    zi[k] := u[2*k];
  end for;
  (fr, fi) := transform(zr, zi, wr, wi, 2);
  xr[1] := fr[1] + fi[1];
  xi[1] := 0;
  xr[h + 1] := fr[1] - fi[1];
  xi[h + 1] := 0;
  // X[k] = (Z[k] + conj(Z[h-k]))/2 - (i/2) exp(-2 pi i k/n) (Z[k] - conj(Z[h-k]))
  for k in 1:h - 1 loop
    sumr := fr[k + 1] + fr[h - k + 1];
    sumi := fi[k + 1] - fi[h - k + 1];
    difr := fr[k + 1] - fr[h - k + 1];
    difi := fi[k + 1] + fi[h - k + 1];
    gr := wr[k + 1]*difr - wi[k + 1]*difi;
    gi := wr[k + 1]*difi + wi[k + 1]*difr;
    xr[k + 1] := 0.5*(sumr + gi);
    xi[k + 1] := 0.5*(sumi - gr);
  end for;
  annotation(Documentation(info = "<html>
<p>A real sequence of length n has a conjugate-symmetric transform, so only
bins 0 to n/2 are returned. The samples are transformed as one complex
sequence of length n/2 and then split, which halves the work of
<a href=\"modelica://Rumoca.FFT.complexForward\">complexForward</a>.</p>
</html>"));
end realForward;
