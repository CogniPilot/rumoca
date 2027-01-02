within Rumoca.Tests;
model FFTTests "Fast Fourier transforms against the direct DFT"
  function directDFT "X[k] = sum_j x[j] exp(-2 pi i j k/n), term by term"
    input Real re[:];
    input Real im[size(re, 1)];
    output Real xr[size(re, 1)];
    output Real xi[size(re, 1)];
  protected
    Integer n = size(re, 1);
    Real angle;
  algorithm
    for k in 0:n - 1 loop
      xr[k + 1] := 0;
      xi[k + 1] := 0;
      for j in 0:n - 1 loop
        angle := 6.283185307179586476925286766559*mod(j*k, n)/n;
        xr[k + 1] := xr[k + 1] + re[j + 1]*cos(angle) + im[j + 1]*sin(angle);
        xi[k + 1] := xi[k + 1] + im[j + 1]*cos(angle) - re[j + 1]*sin(angle);
      end for;
    end for;
    annotation(Documentation(info="<html>
<p>Supply equal-length real and imaginary vectors. Output index 1 holds the sum of the
samples. For real input {1,−1} and zero imaginary parts, the two bins are 0 and 2 up to
rounding.</p>
</html>"));
  end directDFT;

  function signal "A deterministic, non-symmetric test sequence"
    input Integer n;
    input Real phase;
    output Real x[n];
  algorithm
    for j in 1:n loop
      x[j] := sin(0.7*j + phase) + 0.3*cos(2.1*j*j + phase) + 0.01*j;
    end for;
    annotation(Documentation(info="<html>
<p>Use different phases to generate reproducible real and imaginary parts. The quadratic
cosine argument and linear trend break simple symmetries that could mask an indexing
error.</p>
</html>"));
  end signal;

  function maxDifference "Largest real or imaginary component error"
    input Real ar[:];
    input Real ai[size(ar, 1)];
    input Real br[size(ar, 1)];
    input Real bi[size(ar, 1)];
    output Real difference;
  algorithm
    difference := 0;
    for k in 1:size(ar, 1) loop
      difference := max(difference, max(abs(ar[k] - br[k]), abs(ai[k] - bi[k])));
    end for;
    annotation(Documentation(info="<html>
<p>Supply two complex vectors as four equal-length real arrays. The result takes the largest
absolute component error. A single discrepancy of 3 + 4i therefore contributes 4, even though
its complex magnitude is 5.</p>
</html>"));
  end maxDifference;

  function complexMatches "complexForward agrees with the direct DFT"
    input Real re[:];
    input Real im[size(re, 1)];
    output Boolean matches;
  protected
    Real fr[size(re, 1)];
    Real fi[size(re, 1)];
    Real dr[size(re, 1)];
    Real di[size(re, 1)];
  algorithm
    (fr, fi) := FFT.complexForward(re, im);
    (dr, di) := directDFT(re, im);
    matches := maxDifference(fr, fi, dr, di) < 1e-9*size(re, 1);
    annotation(Documentation(info="<html>
<p>Compare the forward transform to
<a href=\"modelica://Rumoca.Tests.FFTTests.directDFT\">directDFT</a> with the same real and
imaginary inputs. The test requires the largest component error to be below 10<sup>−9</sup>
times the sample count.</p>
</html>"));
  end complexMatches;

  function realMatches "realForward and amplitudesAndPhases agree with the direct DFT"
    input Real u[:];
    output Boolean matches;
  protected
    Integer n = size(u, 1);
    Integer nf = div(size(u, 1), 2) + 1;
    Real fr[div(size(u, 1), 2) + 1];
    Real fi[div(size(u, 1), 2) + 1];
    Real dr[size(u, 1)];
    Real di[size(u, 1)];
    Integer info;
    Real amplitudes[div(size(u, 1), 2) + 1];
    Real phases[div(size(u, 1), 2) + 1];
  algorithm
    (fr, fi) := FFT.realForward(u);
    (dr, di) := directDFT(u, zeros(n));
    matches := maxDifference(fr, fi, dr[1:nf], di[1:nf]) < 1e-9*n;
    (info, amplitudes, phases) := FFT.amplitudesAndPhases(u);
    matches := matches and info == 0;
    for k in 1:nf loop
      matches := matches
        and abs(amplitudes[k] - sqrt(dr[k]^2 + di[k]^2)/nf) < 1e-9*n
        and (sqrt(dr[k]^2 + di[k]^2) < 1e-6
          or abs(sin(phases[k] - atan2(di[k], dr[k]))) < 1e-9*n);
    end for;
    annotation(Documentation(info="<html>
<p>For n real samples the check uses the first floor(n/2)+1 bins of the direct transform. It
checks amplitudes and skips the phase comparison when the reference magnitude is below
10<sup>−6</sup>.</p>
</html>"));
  end realMatches;

  function roundTrips "The inverses return what the forward transforms took"
    input Real u[:];
    input Real v[size(u, 1)];
    output Boolean matches;
  protected
    Real fr[size(u, 1)];
    Real fi[size(u, 1)];
    Real br[size(u, 1)];
    Real bi[size(u, 1)];
    Real hr[div(size(u, 1), 2) + 1];
    Real hi[div(size(u, 1), 2) + 1];
    Real w[2*div(size(u, 1), 2)];
  algorithm
    (fr, fi) := FFT.complexForward(u, v);
    (br, bi) := FFT.complexInverse(fr, fi);
    matches := maxDifference(br, bi, u, v) < 1e-12*size(u, 1);
    if mod(size(u, 1), 2) == 0 then
      (hr, hi) := FFT.realForward(u);
      w := FFT.realInverse(hr, hi);
      matches := matches and maxDifference(w, zeros(size(u, 1)), u, zeros(size(u, 1))) < 1e-12*size(u, 1);
    end if;
    annotation(Documentation(info="<html>
<p>Check the complex transform and its inverse at every length. Even lengths also exercise the
real pair. Use this to check normalization after inversion.
<a href=\"modelica://Rumoca.Tests.FFTTests.complexMatches\">complexMatches</a> supplies a
separate check of the forward sign convention.</p>
</html>"));
  end roundTrips;

  function powerOfTwoMatches "powerOfTwo returns what mixedRadix returns, over tables of stride 1 and 2"
    input Real re[:];
    input Real im[size(re, 1)];
    output Boolean matches;
  protected
    Integer n = size(re, 1);
    Real wr[size(re, 1)];
    Real wi[size(re, 1)];
    Real vr[2*size(re, 1)];
    Real vi[2*size(re, 1)];
    Real ar[size(re, 1)];
    Real ai[size(re, 1)];
    Real br[size(re, 1)];
    Real bi[size(re, 1)];
    Real cr[size(re, 1)];
    Real ci[size(re, 1)];
    Real dr[size(re, 1)];
    Real di[size(re, 1)];
  algorithm
    (wr, wi) := FFT.twiddles(n);
    (vr, vi) := FFT.twiddles(2*n);
    (ar, ai) := FFT.powerOfTwo(re, im, wr, wi, 1);
    (br, bi) := FFT.mixedRadix(re, im, wr, wi, 1);
    (cr, ci) := FFT.powerOfTwo(re, im, vr, vi, 2);
    (dr, di) := FFT.mixedRadix(re, im, vr, vi, 2);
    // Exactly equal: the same operations on the same values.
    matches := maxDifference(ar, ai, br, bi) <= 0 and maxDifference(cr, ci, dr, di) <= 0;
    annotation(Documentation(info="<html>
<p>Compare the specialized transform with the mixed-radix result for the same signal. The two
table strides exercise coefficient indexing independently of the signal length.</p>
</html>"));
  end powerOfTwoMatches;

  function factorsMultiplyBack "The stage radices of n multiply back to n"
    input Integer n;
    output Boolean matches;
  protected
    Integer radix[32];
    Integer stages;
    Integer product;
  algorithm
    (radix, stages) := FFT.factors(n);
    product := 1;
    for stage in 1:stages loop
      product := product*radix[stage];
    end for;
    matches := product == n;
    annotation(Documentation(info="<html>
<p>The product of the stage radices must equal the requested transform length. This check can
detect a missing stage before considering the numerical error in a transform.</p>
</html>"));
  end factorsMultiplyBack;

  function run "Check transforms across a range of factorizations"
    output Boolean passed;
  protected
    Integer info;
    Real amplitudes[2];
    Real phases[2];
  algorithm
    assert(complexMatches(signal(1, 0.0), signal(1, 1.3)), "complexForward differs from the direct DFT at length 1");
    assert(complexMatches(signal(2, 0.0), signal(2, 1.3)), "complexForward differs from the direct DFT at length 2");
    assert(complexMatches(signal(3, 0.0), signal(3, 1.3)), "complexForward differs from the direct DFT at length 3");
    assert(complexMatches(signal(4, 0.0), signal(4, 1.3)), "complexForward differs from the direct DFT at length 4");
    assert(complexMatches(signal(5, 0.0), signal(5, 1.3)), "complexForward differs from the direct DFT at length 5");
    assert(complexMatches(signal(6, 0.0), signal(6, 1.3)), "complexForward differs from the direct DFT at length 6");
    assert(complexMatches(signal(7, 0.0), signal(7, 1.3)), "complexForward differs from the direct DFT at length 7");
    assert(complexMatches(signal(8, 0.0), signal(8, 1.3)), "complexForward differs from the direct DFT at length 8");
    assert(complexMatches(signal(9, 0.0), signal(9, 1.3)), "complexForward differs from the direct DFT at length 9");
    assert(complexMatches(signal(12, 0.0), signal(12, 1.3)), "complexForward differs from the direct DFT at length 12");
    assert(complexMatches(signal(15, 0.0), signal(15, 1.3)), "complexForward differs from the direct DFT at length 15");
    assert(complexMatches(signal(16, 0.0), signal(16, 1.3)), "complexForward differs from the direct DFT at length 16");
    assert(complexMatches(signal(25, 0.0), signal(25, 1.3)), "complexForward differs from the direct DFT at length 25");
    assert(complexMatches(signal(30, 0.0), signal(30, 1.3)), "complexForward differs from the direct DFT at length 30");
    assert(complexMatches(signal(49, 0.0), signal(49, 1.3)), "complexForward differs from the direct DFT at length 49");
    assert(complexMatches(signal(64, 0.0), signal(64, 1.3)), "complexForward differs from the direct DFT at length 64");
    assert(complexMatches(signal(77, 0.0), signal(77, 1.3)), "complexForward differs from the direct DFT at length 77");
    assert(complexMatches(signal(100, 0.0), signal(100, 1.3)), "complexForward differs from the direct DFT at length 100");
    assert(complexMatches(signal(120, 0.0), signal(120, 1.3)), "complexForward differs from the direct DFT at length 120");
    assert(complexMatches(signal(128, 0.0), signal(128, 1.3)), "complexForward differs from the direct DFT at length 128");
    assert(complexMatches(signal(210, 0.0), signal(210, 1.3)), "complexForward differs from the direct DFT at length 210");
    assert(complexMatches(signal(256, 0.0), signal(256, 1.3)), "complexForward differs from the direct DFT at length 256");
    assert(powerOfTwoMatches(signal(1, 0.0), signal(1, 1.3)), "powerOfTwo differs from mixedRadix at length 1");
    assert(powerOfTwoMatches(signal(2, 0.0), signal(2, 1.3)), "powerOfTwo differs from mixedRadix at length 2");
    assert(powerOfTwoMatches(signal(4, 0.0), signal(4, 1.3)), "powerOfTwo differs from mixedRadix at length 4");
    assert(powerOfTwoMatches(signal(8, 0.0), signal(8, 1.3)), "powerOfTwo differs from mixedRadix at length 8");
    assert(powerOfTwoMatches(signal(16, 0.0), signal(16, 1.3)), "powerOfTwo differs from mixedRadix at length 16");
    assert(powerOfTwoMatches(signal(32, 0.0), signal(32, 1.3)), "powerOfTwo differs from mixedRadix at length 32");
    assert(powerOfTwoMatches(signal(64, 0.0), signal(64, 1.3)), "powerOfTwo differs from mixedRadix at length 64");
    assert(powerOfTwoMatches(signal(128, 0.0), signal(128, 1.3)), "powerOfTwo differs from mixedRadix at length 128");
    assert(powerOfTwoMatches(signal(256, 0.0), signal(256, 1.3)), "powerOfTwo differs from mixedRadix at length 256");
    assert(powerOfTwoMatches(signal(512, 0.0), signal(512, 1.3)), "powerOfTwo differs from mixedRadix at length 512");
    assert(powerOfTwoMatches(signal(1024, 0.0), signal(1024, 1.3)), "powerOfTwo differs from mixedRadix at length 1024");
    assert(powerOfTwoMatches(signal(2048, 0.0), signal(2048, 1.3)), "powerOfTwo differs from mixedRadix at length 2048");
    assert(powerOfTwoMatches(signal(4096, 0.0), signal(4096, 1.3)), "powerOfTwo differs from mixedRadix at length 4096");
    assert(powerOfTwoMatches(signal(8192, 0.0), signal(8192, 1.3)), "powerOfTwo differs from mixedRadix at length 8192");
    assert(powerOfTwoMatches(signal(16384, 0.0), signal(16384, 1.3)), "powerOfTwo differs from mixedRadix at length 16384");
    assert(powerOfTwoMatches(signal(32768, 0.0), signal(32768, 1.3)), "powerOfTwo differs from mixedRadix at length 32768");
    assert(powerOfTwoMatches(signal(65536, 0.0), signal(65536, 1.3)), "powerOfTwo differs from mixedRadix at length 65536");
    assert(realMatches(signal(2, 0.4)), "realForward differs from the direct DFT at length 2");
    assert(realMatches(signal(4, 0.4)), "realForward differs from the direct DFT at length 4");
    assert(realMatches(signal(6, 0.4)), "realForward differs from the direct DFT at length 6");
    assert(realMatches(signal(10, 0.4)), "realForward differs from the direct DFT at length 10");
    assert(realMatches(signal(14, 0.4)), "realForward differs from the direct DFT at length 14");
    assert(realMatches(signal(16, 0.4)), "realForward differs from the direct DFT at length 16");
    assert(realMatches(signal(30, 0.4)), "realForward differs from the direct DFT at length 30");
    assert(realMatches(signal(64, 0.4)), "realForward differs from the direct DFT at length 64");
    assert(realMatches(signal(100, 0.4)), "realForward differs from the direct DFT at length 100");
    assert(realMatches(signal(200, 0.4)), "realForward differs from the direct DFT at length 200");
    assert(realMatches(signal(256, 0.4)), "realForward differs from the direct DFT at length 256");
    assert(realMatches(signal(1000, 0.4)), "realForward differs from the direct DFT at length 1000");
    assert(factorsMultiplyBack(1), "factors does not multiply back to 1");
    assert(factorsMultiplyBack(2), "factors does not multiply back to 2");
    assert(factorsMultiplyBack(12), "factors does not multiply back to 12");
    assert(factorsMultiplyBack(97), "factors does not multiply back to 97");
    assert(factorsMultiplyBack(1000), "factors does not multiply back to 1000");
    assert(factorsMultiplyBack(2000), "factors does not multiply back to 2000");
    assert(factorsMultiplyBack(65536), "factors does not multiply back to 65536");
    assert(factorsMultiplyBack(1000003), "factors does not multiply back to 1000003");
    assert(roundTrips(signal(2, 0.2), signal(2, 0.9)), "inverse transforms do not round-trip at length 2");
    assert(roundTrips(signal(3, 0.2), signal(3, 0.9)), "inverse transforms do not round-trip at length 3");
    assert(roundTrips(signal(6, 0.2), signal(6, 0.9)), "inverse transforms do not round-trip at length 6");
    assert(roundTrips(signal(7, 0.2), signal(7, 0.9)), "inverse transforms do not round-trip at length 7");
    assert(roundTrips(signal(16, 0.2), signal(16, 0.9)), "inverse transforms do not round-trip at length 16");
    assert(roundTrips(signal(30, 0.2), signal(30, 0.9)), "inverse transforms do not round-trip at length 30");
    assert(roundTrips(signal(98, 0.2), signal(98, 0.9)), "inverse transforms do not round-trip at length 98");
    assert(roundTrips(signal(128, 0.2), signal(128, 0.9)), "inverse transforms do not round-trip at length 128");
    assert(roundTrips(signal(1000, 0.2), signal(1000, 0.9)), "inverse transforms do not round-trip at length 1000");
    (info, amplitudes, phases) := FFT.amplitudesAndPhases({1.0, 2.0, 3.0});
    assert(info == 1, "An odd length must report info = 1");
    passed := true;
    annotation(Documentation(info="<html>
<p>Run the fixed set of transform checks together. It includes small primes and composite
sizes for direct comparison, and powers of two for the specialized path. An assertion
identifies the first failed comparison.</p>
</html>"));
  end run;

  parameter Boolean passed = run();
equation
  annotation(Documentation(info="<html>
<p>The reference sum uses the negative exponential convention. Compare complex and real
transforms with that direct sum, then check the inverse separately. A round trip alone could
hide a sign convention shared by both transforms.</p>
</html>"));
end FFTTests;
