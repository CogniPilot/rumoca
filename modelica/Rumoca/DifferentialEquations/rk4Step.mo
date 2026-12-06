within Rumoca.DifferentialEquations;
function rk4Step "One classical fourth-order Runge-Kutta step with a cubic continuous extension"
  input RightHandSide f;
  input Real t;
  input Real x[:];
  input Real h;
  output Real xNext[size(x, 1)];
  output Real dense[size(x, 1), 4] "Coefficients for interpolateStep";
protected
  Real stageTime;
  Real stageState[size(x, 1)];
  Real slopes[4, size(x, 1)];
algorithm
  slopes := zeros(4, size(x, 1));
  for stage in 1:4 loop
    (stageTime, stageState) := rk4Stage(t, x, h, stage, slopes);
    slopes[stage, :] := f(stageTime, stageState);
  end for;
  (, xNext) := rk4Stage(t, x, h, 5, slopes);
  dense := rk4Dense(slopes);
  annotation(Inline = true, Documentation(info = "<html><p>Classical RK4 and its continuous extension.
  Hairer, Nørsett and Wanner, <i>Solving Ordinary Differential Equations I</i>,
  2nd edition, sections II.1 and II.6.</p></html>"));
end rk4Step;
