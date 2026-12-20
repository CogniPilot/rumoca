within Rumoca.FFT;
function amplitudesAndPhases "Real FFT in the form of Modelica.Math.FastFourierTransform.rawRealFFT"
  input Real u[:] "Real samples; size(u, 1) must be even";
  output Integer info "0: success; 1: size(u, 1) is odd";
  output Real amplitudes[div(size(u, 1), 2) + 1] "|X[k]|/(n/2 + 1)";
  output Real phases[div(size(u, 1), 2) + 1] "arg X[k] in radians";
protected
  Real xr[div(size(u, 1), 2) + 1];
  Real xi[div(size(u, 1), 2) + 1];
  Integer nf = div(size(u, 1), 2) + 1;
algorithm
  if mod(size(u, 1), 2) <> 0 then
    info := 1;
    amplitudes := zeros(nf);
    phases := zeros(nf);
  else
    info := 0;
    (xr, xi) := realForward(u);
    for k in 1:nf loop
      amplitudes[k] := sqrt(xr[k]*xr[k] + xi[k]*xi[k])/nf;
      phases[k] := atan2(xi[k], xr[k]);
    end for;
  end if;
  annotation(Documentation(info = "<html>
<p>Returns what MSL's <code>rawRealFFT</code> returns: amplitudes divided
by n/2 + 1 and phases from <code>atan2</code>, in radians. It is the
Modelica body that stands in for MSL's external C kernel
<code>ModelicaFFT_kiss_fftr</code>, so <code>info</code> 2 (a work array of
the wrong size) cannot occur.</p>
</html>"));
end amplitudesAndPhases;
