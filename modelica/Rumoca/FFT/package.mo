within Rumoca;
package FFT "Fast Fourier transforms of any length in Modelica"
  annotation(Documentation(info = "<html>
<p>Mixed-radix Stockham transforms written in Modelica, so a model that
needs a spectrum keeps a Modelica body for it instead of an external C
library. These functions return arrays in memory. They never save a
spectrum or prepare a MAT file. Call a separate output function only
when you want to export a result.</p>
<ul>
<li><a href=\"modelica://Rumoca.FFT.complexForward\">complexForward</a>:
complex sequence of any length.</li>
<li><a href=\"modelica://Rumoca.FFT.realForward\">realForward</a>: real
sequence of even length, bins 0 to n/2.</li>
<li><a href=\"modelica://Rumoca.FFT.realForwardGrid\">realForwardGrid</a>:
real grid with an even number of columns, in full frequency order.</li>
<li><a href=\"modelica://Rumoca.FFT.complexInverse\">complexInverse</a> and
<a href=\"modelica://Rumoca.FFT.realInverse\">realInverse</a>: the inverses,
scaled by 1/n so that a round trip returns its input.</li>
<li><a href=\"modelica://Rumoca.FFT.amplitudesAndPhases\">amplitudesAndPhases</a>:
the outputs of <code>Modelica.Math.FastFourierTransform.rawRealFFT</code>.</li>
<li><a href=\"modelica://Rumoca.FFT.transform\">transform</a>,
<a href=\"modelica://Rumoca.FFT.twiddles\">twiddles</a> and
<a href=\"modelica://Rumoca.FFT.factors\">factors</a>: the parts, for callers
that reuse one table of roots.</li>
<li><a href=\"modelica://Rumoca.FFT.radixTwo\">radixTwo</a> and
<a href=\"modelica://Rumoca.FFT.bitReversedIndex\">bitReversedIndex</a>:
radix-2 transforms with reusable roots and an explicit butterfly order.</li>
<li><a href=\"modelica://Rumoca.FFT.radixTwoSquare\">radixTwoSquare</a>,
<a href=\"modelica://Rumoca.FFT.realInverseRadixTwoSquare\">realInverseRadixTwoSquare</a>,
and <a href=\"modelica://Rumoca.FFT.inverseHermitianSeriesSquare\">inverseHermitianSeriesSquare</a>:
two-dimensional transforms and real Fourier-series synthesis.</li>
</ul>
<h4>Conventions</h4>
<p>X[k] = sum<sub>j</sub> x[j] exp(-2&pi;i jk/n), unnormalized, with
<code>x[j + 1]</code> holding x[j]. Lengths whose prime factors are 2, 3 and
5 cost O(n log n). Any other prime factor p is a direct DFT of length p, so
a prime length costs O(n<sup>2</sup>).</p>
<h4>Four samples of a cosine</h4>
<p>With the Rumoca library loaded, evaluate this model and inspect the three
nonnegative frequency bins. Expect <code>re = {0,2,0}</code> and
<code>im = {0,0,0}</code> up to roundoff. The middle bin represents one cycle
in the four-sample window.</p>
<pre>model SpectrumCheck
  Real re[3], im[3];
equation
  (re, im) = Rumoca.FFT.realForward({1.0, 0.0, -1.0, 0.0});
end SpectrumCheck;</pre>
<h4>Where to call it</h4>
<p>Call a transform in a <code>when</code> clause or an algorithm on
sampled data, as <code>Modelica.Blocks.Math.RealFFT</code> does. In a
continuous-time equation the transform can introduce dense dependencies
between inputs and outputs. For sampled measurements, choose the window
length and sample interval explicitly. See <a href=\"modelica://Rumoca.FFT.realForward\">realForward</a>
for a four-sample frequency check.</p>
</html>"));
end FFT;
