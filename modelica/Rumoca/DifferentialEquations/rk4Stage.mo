within Rumoca.DifferentialEquations;
function rk4Stage "Request the next derivative evaluation, or return the endpoint at stage five"
  input Real t;
  input Real x[:];
  input Real h;
  input Integer stage;
  input Real slopes[4, size(x, 1)] "Derivatives at completed stages, in evaluation order";
  output Real stageTime;
  output Real stageState[size(x, 1)];
algorithm
  assert(stage >= 1 and stage <= 5, "RK4 stage must lie between one and five");
  if stage == 1 then
    stageTime := t;
    stageState := x;
  elseif stage == 2 or stage == 3 then
    stageTime := t + h/2;
    stageState := x + (h/2)*slopes[stage - 1, :];
  elseif stage == 4 then
    stageTime := t + h;
    stageState := x + h*slopes[3, :];
  else
    stageTime := t + h;
    stageState := x + h*rk4MeanSlope(slopes);
  end if;
end rk4Stage;
