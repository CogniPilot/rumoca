within Rumoca.FFT;
function transform "Forward complex DFT by mixed-radix Stockham stages over a given twiddle table"
  input Real re[:] "Real parts of the input";
  input Real im[size(re, 1)] "Imaginary parts of the input";
  input Real wr[:] "Real parts of exp(-2 pi i t/size(wr, 1))";
  input Real wi[size(wr, 1)] "Imaginary parts of the same roots";
  input Integer tableStride(min=1) = 1
    "size(wr, 1) = tableStride*size(re, 1): root t of the transform is table entry t*tableStride";
  output Real xr[size(re, 1)] "Real parts of X[k] = sum_j x[j] exp(-2 pi i j k/n)";
  output Real xi[size(re, 1)] "Imaginary parts of X[k]";
protected
  constant Real c3 = -0.5 "cos(2 pi/3)";
  constant Real s3 = 0.86602540378443864676 "sin(2 pi/3)";
  constant Real c51 = 0.30901699437494742410 "cos(2 pi/5)";
  constant Real c52 = -0.80901699437494742410 "cos(4 pi/5)";
  constant Real s51 = 0.95105651629515357212 "sin(2 pi/5)";
  constant Real s52 = 0.58778525229247312917 "sin(4 pi/5)";
  Integer n = size(re, 1);
  Integer radix[32];
  Integer stride[32] "Interleaved sub-transforms before each stage";
  Integer stages;
  Integer r;
  Integer m "Length of each sub-transform after this stage";
  Integer s "Number of interleaved sub-transforms before this stage";
  Integer p "Group within the stage";
  Integer q "Sub-transform within the group";
  Integer k "Output bin of a group";
  Integer i0;
  Integer o;
  Integer ti "Root table index";
  Real yr[size(re, 1)];
  Real yi[size(re, 1)];
  Real w1r;
  Real w1i;
  Real w2r;
  Real w2i;
  Real w3r;
  Real w3i;
  Real w4r;
  Real w4i;
  Real t0r;
  Real t0i;
  Real t1r;
  Real t1i;
  Real t2r;
  Real t2i;
  Real t3r;
  Real t3i;
  Real br;
  Real bi;
  Real sr;
  Real si;
algorithm
  assert(size(wr, 1) == tableStride*n, "Twiddle table length must be tableStride*size(re, 1)");
  (radix, stages) := factors(n);
  xr := re;
  xi := im;
  stride[1] := 1;
  for stage in 1:31 loop
    stride[stage + 1] := stride[stage]*radix[stage];
  end for;
  for stage in 1:max(0, min(stages, 31)) loop
    // Each stage's sizes are computed afresh from the plan and clamped to
    // [1, n], so every loop range below has a translation-time bound.
    r := max(1, min(radix[stage], n));
    s := max(1, min(stride[stage], n));
    m := max(1, min(div(div(n, s), r), n));
    // xr := yr below leaves both names on one value; fresh output buffers
    // keep the stage's element writes from copying the input they read.
    yr := zeros(n);
    yi := zeros(n);
    // One pass per butterfly t = q + s*p, over the n/r groups of r inputs
    // spaced s*m apart. Each group is a length-r DFT whose output k is turned
    // by w^(p*k), with w = exp(-2 pi i/(m*r)); p*k*s < m*r*s = n, so every
    // root index lies in the table. Each radix has its own loop whose range
    // depends on n alone, and the loop body has no branch, so the arrays it
    // updates stay in place.
    if r == 4 then
      for t in 0:div(n, 4) - 1 loop
        p := div(t, s);
        q := t - p*s;
        i0 := 1 + t;
        o := 1 + q + 4*s*p;
        w1r := wr[1 + p*s*tableStride];
        w1i := wi[1 + p*s*tableStride];
        w2r := wr[1 + 2*p*s*tableStride];
        w2i := wi[1 + 2*p*s*tableStride];
        w3r := wr[1 + 3*p*s*tableStride];
        w3i := wi[1 + 3*p*s*tableStride];
        t0r := xr[i0] + xr[i0 + 2*s*m];
        t0i := xi[i0] + xi[i0 + 2*s*m];
        t1r := xr[i0] - xr[i0 + 2*s*m];
        t1i := xi[i0] - xi[i0 + 2*s*m];
        t2r := xr[i0 + s*m] + xr[i0 + 3*s*m];
        t2i := xi[i0 + s*m] + xi[i0 + 3*s*m];
        t3r := xr[i0 + s*m] - xr[i0 + 3*s*m];
        t3i := xi[i0 + s*m] - xi[i0 + 3*s*m];
        yr[o] := t0r + t2r;
        yi[o] := t0i + t2i;
        // b1 = t1 - i*t3
        br := t1r + t3i;
        bi := t1i - t3r;
        yr[o + s] := br*w1r - bi*w1i;
        yi[o + s] := br*w1i + bi*w1r;
        br := t0r - t2r;
        bi := t0i - t2i;
        yr[o + 2*s] := br*w2r - bi*w2i;
        yi[o + 2*s] := br*w2i + bi*w2r;
        // b3 = t1 + i*t3
        br := t1r - t3i;
        bi := t1i + t3r;
        yr[o + 3*s] := br*w3r - bi*w3i;
        yi[o + 3*s] := br*w3i + bi*w3r;
      end for;
    elseif r == 2 then
      for t in 0:div(n, 2) - 1 loop
        p := div(t, s);
        q := t - p*s;
        i0 := 1 + t;
        o := 1 + q + 2*s*p;
        w1r := wr[1 + p*s*tableStride];
        w1i := wi[1 + p*s*tableStride];
        t0r := xr[i0];
        t0i := xi[i0];
        t1r := xr[i0 + s*m];
        t1i := xi[i0 + s*m];
        yr[o] := t0r + t1r;
        yi[o] := t0i + t1i;
        br := t0r - t1r;
        bi := t0i - t1i;
        yr[o + s] := br*w1r - bi*w1i;
        yi[o + s] := br*w1i + bi*w1r;
      end for;
    elseif r == 3 then
      for t in 0:div(n, 3) - 1 loop
        p := div(t, s);
        q := t - p*s;
        i0 := 1 + t;
        o := 1 + q + 3*s*p;
        w1r := wr[1 + p*s*tableStride];
        w1i := wi[1 + p*s*tableStride];
        w2r := wr[1 + 2*p*s*tableStride];
        w2i := wi[1 + 2*p*s*tableStride];
        t1r := xr[i0 + s*m] + xr[i0 + 2*s*m];
        t1i := xi[i0 + s*m] + xi[i0 + 2*s*m];
        t2r := xr[i0 + s*m] - xr[i0 + 2*s*m];
        t2i := xi[i0 + s*m] - xi[i0 + 2*s*m];
        yr[o] := xr[i0] + t1r;
        yi[o] := xi[i0] + t1i;
        t0r := xr[i0] + c3*t1r;
        t0i := xi[i0] + c3*t1i;
        // b1 = t0 - i*s3*t2, b2 = t0 + i*s3*t2
        br := t0r + s3*t2i;
        bi := t0i - s3*t2r;
        yr[o + s] := br*w1r - bi*w1i;
        yi[o + s] := br*w1i + bi*w1r;
        br := t0r - s3*t2i;
        bi := t0i + s3*t2r;
        yr[o + 2*s] := br*w2r - bi*w2i;
        yi[o + 2*s] := br*w2i + bi*w2r;
      end for;
    elseif r == 5 then
      for t in 0:div(n, 5) - 1 loop
        p := div(t, s);
        q := t - p*s;
        i0 := 1 + t;
        o := 1 + q + 5*s*p;
        w1r := wr[1 + p*s*tableStride];
        w1i := wi[1 + p*s*tableStride];
        w2r := wr[1 + 2*p*s*tableStride];
        w2i := wi[1 + 2*p*s*tableStride];
        w3r := wr[1 + 3*p*s*tableStride];
        w3i := wi[1 + 3*p*s*tableStride];
        w4r := wr[1 + 4*p*s*tableStride];
        w4i := wi[1 + 4*p*s*tableStride];
        // t0 = a1 + a4, t1 = a2 + a3, t2 = a1 - a4, t3 = a2 - a3
        t0r := xr[i0 + s*m] + xr[i0 + 4*s*m];
        t0i := xi[i0 + s*m] + xi[i0 + 4*s*m];
        t1r := xr[i0 + 2*s*m] + xr[i0 + 3*s*m];
        t1i := xi[i0 + 2*s*m] + xi[i0 + 3*s*m];
        t2r := xr[i0 + s*m] - xr[i0 + 4*s*m];
        t2i := xi[i0 + s*m] - xi[i0 + 4*s*m];
        t3r := xr[i0 + 2*s*m] - xr[i0 + 3*s*m];
        t3i := xi[i0 + 2*s*m] - xi[i0 + 3*s*m];
        yr[o] := xr[i0] + t0r + t1r;
        yi[o] := xi[i0] + t0i + t1i;
        // b1, b4 = a0 + c51*t0 + c52*t1 -/+ i*(s51*t2 + s52*t3)
        sr := xr[i0] + c51*t0r + c52*t1r;
        si := xi[i0] + c51*t0i + c52*t1i;
        t0r := s51*t2r + s52*t3r;
        t0i := s51*t2i + s52*t3i;
        br := sr + t0i;
        bi := si - t0r;
        yr[o + s] := br*w1r - bi*w1i;
        yi[o + s] := br*w1i + bi*w1r;
        br := sr - t0i;
        bi := si + t0r;
        yr[o + 4*s] := br*w4r - bi*w4i;
        yi[o + 4*s] := br*w4i + bi*w4r;
        // b2, b3 = a0 + c52*(a1 + a4) + c51*(a2 + a3) -/+ i*(s52*t2 - s51*t3)
        sr := xr[i0] + c52*(xr[i0 + s*m] + xr[i0 + 4*s*m]) + c51*t1r;
        si := xi[i0] + c52*(xi[i0 + s*m] + xi[i0 + 4*s*m]) + c51*t1i;
        t0r := s52*t2r - s51*t3r;
        t0i := s52*t2i - s51*t3i;
        br := sr + t0i;
        bi := si - t0r;
        yr[o + 2*s] := br*w2r - bi*w2i;
        yi[o + 2*s] := br*w2i + bi*w2r;
        br := sr - t0i;
        bi := si + t0r;
        yr[o + 3*s] := br*w3r - bi*w3i;
        yi[o + 3*s] := br*w3i + bi*w3r;
      end for;
    else
      // Any other prime radix: a direct length-r DFT per output,
      // b[k] = sum_j a[j] exp(-2 pi i j k/r), then the stage turn. Output
      // t = q + s*p + s*m*k takes group (p, q) to its bin k. This costs
      // O(n*n) per stage; lengths with factors 2, 3 and 5 never take it.
      for t in 0:n - 1 loop
        k := div(t, s*m);
        p := div(t - k*s*m, s);
        q := t - k*s*m - p*s;
        i0 := 1 + q + s*p;
        sr := 0;
        si := 0;
        for j in 0:r - 1 loop
          ti := 1 + mod(j*k, r)*div(n, r)*tableStride;
          sr := sr + xr[i0 + j*s*m]*wr[ti] - xi[i0 + j*s*m]*wi[ti];
          si := si + xr[i0 + j*s*m]*wi[ti] + xi[i0 + j*s*m]*wr[ti];
        end for;
        ti := 1 + p*k*s*tableStride;
        yr[1 + q + s*(r*p + k)] := sr*wr[ti] - si*wi[ti];
        yi[1 + q + s*(r*p + k)] := sr*wi[ti] + si*wr[ti];
      end for;
    end if;
    xr := yr;
    xi := yi;
  end for;
  annotation(Documentation(info = "<html>
<p>The Stockham autosort form: each stage reads one buffer and writes the
other in natural order, so no bit-reversal pass is needed. Radices 2, 3, 4
and 5 have unrolled butterflies and cost O(n log n) in all. Any other prime
factor is a direct DFT stage costing O(n<sup>2</sup>), so every length is
accepted but only 2-, 3- and 5-smooth lengths are fast.</p>
<p>Every loop range depends on n alone and no butterfly loop contains a
branch, so the function compiles to fixed loops that update their buffers in
place.</p>
<p>The caller supplies the roots, so a real transform can share one table
between its half-length complex transform and its split step. Use
<a href=\"modelica://Rumoca.FFT.complexForward\">complexForward</a> to have
the table built for you.</p>
</html>"));
end transform;
