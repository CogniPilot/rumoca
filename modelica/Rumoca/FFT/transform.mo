within Rumoca.FFT;
function transform "Forward complex DFT of any length over a given twiddle table"
  input Real re[:] "Real parts of the input";
  input Real im[size(re, 1)] "Imaginary parts of the input";
  input Real wr[:] "Real parts of exp(-2 pi i t/size(wr, 1))";
  input Real wi[size(wr, 1)] "Imaginary parts of the same roots";
  input Integer tableStride(min=1) = 1
    "size(wr, 1) = tableStride*size(re, 1): root t of the transform is table entry t*tableStride";
  output Real xr[size(re, 1)] "Real parts of X[k] = sum_j x[j] exp(-2 pi i j k/n)";
  output Real xi[size(re, 1)] "Imaginary parts of X[k]";
protected
  Integer odd "size(re, 1) with up to sixteen factors of two divided out";
algorithm
  // One is left exactly when the length is 2^j with j <= 16, the lengths
  // powerOfTwo transforms.
  odd := size(re, 1);
  for j in 1:16 loop
    if mod(odd, 2) == 0 then
      odd := div(odd, 2);
    end if;
  end for;
  if odd == 1 then
    (xr, xi) := powerOfTwo(re, im, wr, wi, tableStride);
  else
    (xr, xi) := mixedRadix(re, im, wr, wi, tableStride);
  end if;
  annotation(Documentation(info = "<html>
<p>Lengths 2<sup>j</sup> with j &le; 16 go to
<a href=\"modelica://Rumoca.FFT.powerOfTwo\">powerOfTwo</a>, whose radix-4
stages have their strides written as literals. Every other length goes to
<a href=\"modelica://Rumoca.FFT.mixedRadix\">mixedRadix</a>, which plans its
stages from the length's factors.</p>
<p>The caller supplies the roots, so a real transform can share one table
between its half-length complex transform and its split step. Use
<a href=\"modelica://Rumoca.FFT.complexForward\">complexForward</a> to have
the table built for you.</p>
</html>"));
end transform;
