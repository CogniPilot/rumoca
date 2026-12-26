within;
partial model F16MSLSweep "Frequency response and proportional root locus of a SISO linearization"
  parameter Integer n(min=1);
  parameter Real A[n,n];
  parameter Real B[n];
  parameter Real C[n];
  parameter Real D=0;
  parameter Real omegaMin=0.01;
  parameter Real omegaMax=100;
  parameter Real gainMax=4;
  output Real omega(unit="rad/s");
  output Real magnitudeDb;
  output Real phaseDegrees;
  output Real gain;
  output Real poleReal[n];
  output Real poleImaginary[n];
protected
  Real response[2*n];
  Real realPart;
  Real imaginaryPart;
  Integer poleStatus;
equation
  omega = omegaMin*(omegaMax/omegaMin)^time;
  response = Modelica.Math.Matrices.solve(
    [-A, -omega*identity(n); omega*identity(n), -A],
    cat(1, B, zeros(n)));
  realPart = C*response[1:n] + D;
  imaginaryPart = C*response[n+1:2*n];
  magnitudeDb = 20*Modelica.Math.log10(sqrt(realPart^2 + imaginaryPart^2));
  phaseDegrees = Modelica.Math.atan2(imaginaryPart, realPart)*180/Modelica.Constants.pi;
  gain = gainMax*time;
  (poleReal, poleImaginary, poleStatus) = Modelica.Math.Matrices.LAPACK.dgeev_eigenValues(
    A - (gain/(1 + gain*D))*outerProduct(B, C));
  assert(poleStatus == 0, "The closed-loop pole calculation failed");
  annotation(experiment(StartTime=0, StopTime=1, Interval=0.0025));
end F16MSLSweep;
