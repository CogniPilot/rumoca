package F16Frequency "Frequency response of the F-16 pitch loop"
  function bode "Return Bode magnitude in dB and phase in degrees"
    input Real A[:,size(A,1)];
    input Real B[size(A,1)];
    input Real C[size(A,1)];
    input Real D;
    input Real omega[:] "Frequency samples in rad/s";
    output Real magnitudeDb[size(omega,1)];
    output Real phaseDegrees[size(omega,1)];
  protected
    Integer n = size(A,1);
    Real response[2*n];
    Real re;
    Real im;
    constant Real pi = 2*asin(1);
  algorithm
    for k in 1:size(omega,1) loop
      response := Modelica.Math.Matrices.solve(
        [-A, -omega[k]*identity(n); omega[k]*identity(n), -A],
        cat(1, B, zeros(n)));
      re := C*response[1:n] + D;
      im := C*response[n+1:2*n];
      magnitudeDb[k] := 20*log10(sqrt(re^2 + im^2));
      phaseDegrees[k] := atan2(im, re)*180/pi;
    end for;
  end bode;
end F16Frequency;
