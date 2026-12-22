within Rumoca.FFT;
function twiddles "Roots of unity exp(-2 pi i t/n) for t = 0, ..., n - 1"
  input Integer n(min=1) "Table length";
  output Real wr[n] "Real parts, cos(2 pi t/n)";
  output Real wi[n] "Imaginary parts, -sin(2 pi t/n)";
protected
  constant Real twoPi = 6.283185307179586476925286766559;
  Real angle;
algorithm
  for t in 0:n - 1 loop
    angle := twoPi*t/n;
    wr[t + 1] := cos(angle);
    wi[t + 1] := -sin(angle);
  end for;
  annotation(Documentation(info = "<html>
<p>Each entry is computed from its own angle, so no rounding accumulates
along the table.</p>
</html>"));
end twiddles;
