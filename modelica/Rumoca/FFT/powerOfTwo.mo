within Rumoca.FFT;
function powerOfTwo "Forward complex DFT of a power-of-two length up to 65536 by radix-4 Stockham stages"
  input Real re[:] "Real parts of the input; size(re, 1) = 2^j with j <= 16";
  input Real im[size(re, 1)] "Imaginary parts of the input";
  input Real wr[:] "Real parts of exp(-2 pi i t/size(wr, 1))";
  input Real wi[size(wr, 1)] "Imaginary parts of the same roots";
  input Integer tableStride(min=1) = 1
    "size(wr, 1) = tableStride*size(re, 1): root t of the transform is table entry t*tableStride";
  output Real xr[size(re, 1)] "Real parts of X[k] = sum_j x[j] exp(-2 pi i j k/n)";
  output Real xi[size(re, 1)] "Imaginary parts of X[k]";
protected
  Integer n = size(re, 1);
  Integer h = div(size(re, 1), 4) "Butterflies per radix-4 stage";
  Integer p "Group within the stage";
  Integer q "Sub-transform within the group";
  Integer i0;
  Integer o;
  Integer d "Table index of the group's first root, less one";
  Boolean inY = false "The latest stage wrote yr, yi";
  Real yr[size(re, 1)];
  Real yi[size(re, 1)];
  Real w1r;
  Real w1i;
  Real w2r;
  Real w2i;
  Real w3r;
  Real w3i;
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
algorithm
  assert(size(wr, 1) == tableStride*n, "Twiddle table length must be tableStride*size(re, 1)");
  xr := re;
  xi := im;
  yr := re;
  yi := im;
  // Stage k is the radix-4 stage of stride s = 4^k; it runs when 4 s <= n.
  // The stages run from k = 0 without gaps, so stage k reads xr, xi when k
  // is even and yr, yi when k is odd. When n = 2 4^k, one radix-2 stage of
  // stride s = n/2 follows the k radix-4 stages; its group roots are all 1,
  // so it has no multiplies. Each stride is written as a literal, so the
  // stages a length does not have drop out at translation and div and mod
  // by s need no division. The radix-4 butterflies are mixedRadix's, in the
  // same operation order.
  if n == 2 then
    for t in 0:0 loop
      t0r := xr[1 + t]; t0i := xi[1 + t]; t1r := xr[2 + t]; t1i := xi[2 + t];
      yr[1 + t] := t0r + t1r; yi[1 + t] := t0i + t1i;
      yr[2 + t] := t0r - t1r; yi[2 + t] := t0i - t1i;
    end for;
    inY := true;
  end if;
  if 4 <= n then
    for t in 0:h - 1 loop
      i0 := 1 + t; o := 1 + 4*t; d := tableStride*t;
      w1r := wr[1 + d]; w1i := wi[1 + d]; w2r := wr[1 + 2*d]; w2i := wi[1 + 2*d]; w3r := wr[1 + 3*d]; w3i := wi[1 + 3*d];
      t0r := xr[i0] + xr[i0 + 2*h]; t0i := xi[i0] + xi[i0 + 2*h];
      t1r := xr[i0] - xr[i0 + 2*h]; t1i := xi[i0] - xi[i0 + 2*h];
      t2r := xr[i0 + h] + xr[i0 + 3*h]; t2i := xi[i0 + h] + xi[i0 + 3*h];
      t3r := xr[i0 + h] - xr[i0 + 3*h]; t3i := xi[i0 + h] - xi[i0 + 3*h];
      yr[o] := t0r + t2r; yi[o] := t0i + t2i;
      br := t1r + t3i; bi := t1i - t3r;
      yr[o + 1] := br*w1r - bi*w1i; yi[o + 1] := br*w1i + bi*w1r;
      br := t0r - t2r; bi := t0i - t2i;
      yr[o + 2] := br*w2r - bi*w2i; yi[o + 2] := br*w2i + bi*w2r;
      br := t1r - t3i; bi := t1i + t3r;
      yr[o + 3] := br*w3r - bi*w3i; yi[o + 3] := br*w3i + bi*w3r;
    end for;
    inY := true;
  end if;
  if n == 8 then
    for t in 0:3 loop
      t0r := yr[1 + t]; t0i := yi[1 + t]; t1r := yr[5 + t]; t1i := yi[5 + t];
      xr[1 + t] := t0r + t1r; xi[1 + t] := t0i + t1i;
      xr[5 + t] := t0r - t1r; xi[5 + t] := t0i - t1i;
    end for;
    inY := false;
  end if;
  if 16 <= n then
    for t in 0:h - 1 loop
      p := div(t, 4); q := mod(t, 4); i0 := 1 + t; o := 1 + q + 16*p; d := 4*tableStride*p;
      w1r := wr[1 + d]; w1i := wi[1 + d]; w2r := wr[1 + 2*d]; w2i := wi[1 + 2*d]; w3r := wr[1 + 3*d]; w3i := wi[1 + 3*d];
      t0r := yr[i0] + yr[i0 + 2*h]; t0i := yi[i0] + yi[i0 + 2*h];
      t1r := yr[i0] - yr[i0 + 2*h]; t1i := yi[i0] - yi[i0 + 2*h];
      t2r := yr[i0 + h] + yr[i0 + 3*h]; t2i := yi[i0 + h] + yi[i0 + 3*h];
      t3r := yr[i0 + h] - yr[i0 + 3*h]; t3i := yi[i0 + h] - yi[i0 + 3*h];
      xr[o] := t0r + t2r; xi[o] := t0i + t2i;
      br := t1r + t3i; bi := t1i - t3r;
      xr[o + 4] := br*w1r - bi*w1i; xi[o + 4] := br*w1i + bi*w1r;
      br := t0r - t2r; bi := t0i - t2i;
      xr[o + 8] := br*w2r - bi*w2i; xi[o + 8] := br*w2i + bi*w2r;
      br := t1r - t3i; bi := t1i + t3r;
      xr[o + 12] := br*w3r - bi*w3i; xi[o + 12] := br*w3i + bi*w3r;
    end for;
    inY := false;
  end if;
  if n == 32 then
    for t in 0:15 loop
      t0r := xr[1 + t]; t0i := xi[1 + t]; t1r := xr[17 + t]; t1i := xi[17 + t];
      yr[1 + t] := t0r + t1r; yi[1 + t] := t0i + t1i;
      yr[17 + t] := t0r - t1r; yi[17 + t] := t0i - t1i;
    end for;
    inY := true;
  end if;
  if 64 <= n then
    for t in 0:h - 1 loop
      p := div(t, 16); q := mod(t, 16); i0 := 1 + t; o := 1 + q + 64*p; d := 16*tableStride*p;
      w1r := wr[1 + d]; w1i := wi[1 + d]; w2r := wr[1 + 2*d]; w2i := wi[1 + 2*d]; w3r := wr[1 + 3*d]; w3i := wi[1 + 3*d];
      t0r := xr[i0] + xr[i0 + 2*h]; t0i := xi[i0] + xi[i0 + 2*h];
      t1r := xr[i0] - xr[i0 + 2*h]; t1i := xi[i0] - xi[i0 + 2*h];
      t2r := xr[i0 + h] + xr[i0 + 3*h]; t2i := xi[i0 + h] + xi[i0 + 3*h];
      t3r := xr[i0 + h] - xr[i0 + 3*h]; t3i := xi[i0 + h] - xi[i0 + 3*h];
      yr[o] := t0r + t2r; yi[o] := t0i + t2i;
      br := t1r + t3i; bi := t1i - t3r;
      yr[o + 16] := br*w1r - bi*w1i; yi[o + 16] := br*w1i + bi*w1r;
      br := t0r - t2r; bi := t0i - t2i;
      yr[o + 32] := br*w2r - bi*w2i; yi[o + 32] := br*w2i + bi*w2r;
      br := t1r - t3i; bi := t1i + t3r;
      yr[o + 48] := br*w3r - bi*w3i; yi[o + 48] := br*w3i + bi*w3r;
    end for;
    inY := true;
  end if;
  if n == 128 then
    for t in 0:63 loop
      t0r := yr[1 + t]; t0i := yi[1 + t]; t1r := yr[65 + t]; t1i := yi[65 + t];
      xr[1 + t] := t0r + t1r; xi[1 + t] := t0i + t1i;
      xr[65 + t] := t0r - t1r; xi[65 + t] := t0i - t1i;
    end for;
    inY := false;
  end if;
  if 256 <= n then
    for t in 0:h - 1 loop
      p := div(t, 64); q := mod(t, 64); i0 := 1 + t; o := 1 + q + 256*p; d := 64*tableStride*p;
      w1r := wr[1 + d]; w1i := wi[1 + d]; w2r := wr[1 + 2*d]; w2i := wi[1 + 2*d]; w3r := wr[1 + 3*d]; w3i := wi[1 + 3*d];
      t0r := yr[i0] + yr[i0 + 2*h]; t0i := yi[i0] + yi[i0 + 2*h];
      t1r := yr[i0] - yr[i0 + 2*h]; t1i := yi[i0] - yi[i0 + 2*h];
      t2r := yr[i0 + h] + yr[i0 + 3*h]; t2i := yi[i0 + h] + yi[i0 + 3*h];
      t3r := yr[i0 + h] - yr[i0 + 3*h]; t3i := yi[i0 + h] - yi[i0 + 3*h];
      xr[o] := t0r + t2r; xi[o] := t0i + t2i;
      br := t1r + t3i; bi := t1i - t3r;
      xr[o + 64] := br*w1r - bi*w1i; xi[o + 64] := br*w1i + bi*w1r;
      br := t0r - t2r; bi := t0i - t2i;
      xr[o + 128] := br*w2r - bi*w2i; xi[o + 128] := br*w2i + bi*w2r;
      br := t1r - t3i; bi := t1i + t3r;
      xr[o + 192] := br*w3r - bi*w3i; xi[o + 192] := br*w3i + bi*w3r;
    end for;
    inY := false;
  end if;
  if n == 512 then
    for t in 0:255 loop
      t0r := xr[1 + t]; t0i := xi[1 + t]; t1r := xr[257 + t]; t1i := xi[257 + t];
      yr[1 + t] := t0r + t1r; yi[1 + t] := t0i + t1i;
      yr[257 + t] := t0r - t1r; yi[257 + t] := t0i - t1i;
    end for;
    inY := true;
  end if;
  if 1024 <= n then
    for t in 0:h - 1 loop
      p := div(t, 256); q := mod(t, 256); i0 := 1 + t; o := 1 + q + 1024*p; d := 256*tableStride*p;
      w1r := wr[1 + d]; w1i := wi[1 + d]; w2r := wr[1 + 2*d]; w2i := wi[1 + 2*d]; w3r := wr[1 + 3*d]; w3i := wi[1 + 3*d];
      t0r := xr[i0] + xr[i0 + 2*h]; t0i := xi[i0] + xi[i0 + 2*h];
      t1r := xr[i0] - xr[i0 + 2*h]; t1i := xi[i0] - xi[i0 + 2*h];
      t2r := xr[i0 + h] + xr[i0 + 3*h]; t2i := xi[i0 + h] + xi[i0 + 3*h];
      t3r := xr[i0 + h] - xr[i0 + 3*h]; t3i := xi[i0 + h] - xi[i0 + 3*h];
      yr[o] := t0r + t2r; yi[o] := t0i + t2i;
      br := t1r + t3i; bi := t1i - t3r;
      yr[o + 256] := br*w1r - bi*w1i; yi[o + 256] := br*w1i + bi*w1r;
      br := t0r - t2r; bi := t0i - t2i;
      yr[o + 512] := br*w2r - bi*w2i; yi[o + 512] := br*w2i + bi*w2r;
      br := t1r - t3i; bi := t1i + t3r;
      yr[o + 768] := br*w3r - bi*w3i; yi[o + 768] := br*w3i + bi*w3r;
    end for;
    inY := true;
  end if;
  if n == 2048 then
    for t in 0:1023 loop
      t0r := yr[1 + t]; t0i := yi[1 + t]; t1r := yr[1025 + t]; t1i := yi[1025 + t];
      xr[1 + t] := t0r + t1r; xi[1 + t] := t0i + t1i;
      xr[1025 + t] := t0r - t1r; xi[1025 + t] := t0i - t1i;
    end for;
    inY := false;
  end if;
  if 4096 <= n then
    for t in 0:h - 1 loop
      p := div(t, 1024); q := mod(t, 1024); i0 := 1 + t; o := 1 + q + 4096*p; d := 1024*tableStride*p;
      w1r := wr[1 + d]; w1i := wi[1 + d]; w2r := wr[1 + 2*d]; w2i := wi[1 + 2*d]; w3r := wr[1 + 3*d]; w3i := wi[1 + 3*d];
      t0r := yr[i0] + yr[i0 + 2*h]; t0i := yi[i0] + yi[i0 + 2*h];
      t1r := yr[i0] - yr[i0 + 2*h]; t1i := yi[i0] - yi[i0 + 2*h];
      t2r := yr[i0 + h] + yr[i0 + 3*h]; t2i := yi[i0 + h] + yi[i0 + 3*h];
      t3r := yr[i0 + h] - yr[i0 + 3*h]; t3i := yi[i0 + h] - yi[i0 + 3*h];
      xr[o] := t0r + t2r; xi[o] := t0i + t2i;
      br := t1r + t3i; bi := t1i - t3r;
      xr[o + 1024] := br*w1r - bi*w1i; xi[o + 1024] := br*w1i + bi*w1r;
      br := t0r - t2r; bi := t0i - t2i;
      xr[o + 2048] := br*w2r - bi*w2i; xi[o + 2048] := br*w2i + bi*w2r;
      br := t1r - t3i; bi := t1i + t3r;
      xr[o + 3072] := br*w3r - bi*w3i; xi[o + 3072] := br*w3i + bi*w3r;
    end for;
    inY := false;
  end if;
  if n == 8192 then
    for t in 0:4095 loop
      t0r := xr[1 + t]; t0i := xi[1 + t]; t1r := xr[4097 + t]; t1i := xi[4097 + t];
      yr[1 + t] := t0r + t1r; yi[1 + t] := t0i + t1i;
      yr[4097 + t] := t0r - t1r; yi[4097 + t] := t0i - t1i;
    end for;
    inY := true;
  end if;
  if 16384 <= n then
    for t in 0:h - 1 loop
      p := div(t, 4096); q := mod(t, 4096); i0 := 1 + t; o := 1 + q + 16384*p; d := 4096*tableStride*p;
      w1r := wr[1 + d]; w1i := wi[1 + d]; w2r := wr[1 + 2*d]; w2i := wi[1 + 2*d]; w3r := wr[1 + 3*d]; w3i := wi[1 + 3*d];
      t0r := xr[i0] + xr[i0 + 2*h]; t0i := xi[i0] + xi[i0 + 2*h];
      t1r := xr[i0] - xr[i0 + 2*h]; t1i := xi[i0] - xi[i0 + 2*h];
      t2r := xr[i0 + h] + xr[i0 + 3*h]; t2i := xi[i0 + h] + xi[i0 + 3*h];
      t3r := xr[i0 + h] - xr[i0 + 3*h]; t3i := xi[i0 + h] - xi[i0 + 3*h];
      yr[o] := t0r + t2r; yi[o] := t0i + t2i;
      br := t1r + t3i; bi := t1i - t3r;
      yr[o + 4096] := br*w1r - bi*w1i; yi[o + 4096] := br*w1i + bi*w1r;
      br := t0r - t2r; bi := t0i - t2i;
      yr[o + 8192] := br*w2r - bi*w2i; yi[o + 8192] := br*w2i + bi*w2r;
      br := t1r - t3i; bi := t1i + t3r;
      yr[o + 12288] := br*w3r - bi*w3i; yi[o + 12288] := br*w3i + bi*w3r;
    end for;
    inY := true;
  end if;
  if n == 32768 then
    for t in 0:16383 loop
      t0r := yr[1 + t]; t0i := yi[1 + t]; t1r := yr[16385 + t]; t1i := yi[16385 + t];
      xr[1 + t] := t0r + t1r; xi[1 + t] := t0i + t1i;
      xr[16385 + t] := t0r - t1r; xi[16385 + t] := t0i - t1i;
    end for;
    inY := false;
  end if;
  if 65536 <= n then
    for t in 0:h - 1 loop
      p := div(t, 16384); q := mod(t, 16384); i0 := 1 + t; o := 1 + q + 65536*p; d := 16384*tableStride*p;
      w1r := wr[1 + d]; w1i := wi[1 + d]; w2r := wr[1 + 2*d]; w2i := wi[1 + 2*d]; w3r := wr[1 + 3*d]; w3i := wi[1 + 3*d];
      t0r := yr[i0] + yr[i0 + 2*h]; t0i := yi[i0] + yi[i0 + 2*h];
      t1r := yr[i0] - yr[i0 + 2*h]; t1i := yi[i0] - yi[i0 + 2*h];
      t2r := yr[i0 + h] + yr[i0 + 3*h]; t2i := yi[i0 + h] + yi[i0 + 3*h];
      t3r := yr[i0 + h] - yr[i0 + 3*h]; t3i := yi[i0 + h] - yi[i0 + 3*h];
      xr[o] := t0r + t2r; xi[o] := t0i + t2i;
      br := t1r + t3i; bi := t1i - t3r;
      xr[o + 16384] := br*w1r - bi*w1i; xi[o + 16384] := br*w1i + bi*w1r;
      br := t0r - t2r; bi := t0i - t2i;
      xr[o + 32768] := br*w2r - bi*w2i; xi[o + 32768] := br*w2i + bi*w2r;
      br := t1r - t3i; bi := t1i + t3r;
      xr[o + 49152] := br*w3r - bi*w3i; xi[o + 49152] := br*w3i + bi*w3r;
    end for;
    inY := false;
  end if;
  if inY then
    xr := yr;
    xi := yi;
  end if;
  annotation(Documentation(info = "<html>
<p>The power-of-two case of <a href=\"modelica://Rumoca.FFT.transform\">transform</a>,
which calls it for every length 2<sup>j</sup> with j &le; 16. Its radix-4
stages perform the operations of
<a href=\"modelica://Rumoca.FFT.mixedRadix\">mixedRadix</a>'s radix-4 stages
in the same order. Its final radix-2 stage leaves out the multiplication by
the root 1, so for finite input it returns what mixedRadix returns, except
possibly for the sign of a zero.</p>
<p>Every stage has its stride written as a literal, from 1 to 4<sup>7</sup>,
so a call at a given length keeps only that length's stages, each with a
constant stride.</p>
</html>"));
end powerOfTwo;
