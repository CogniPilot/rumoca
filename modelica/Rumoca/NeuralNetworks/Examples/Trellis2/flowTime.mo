within Rumoca.NeuralNetworks.Examples.Trellis2;
function flowTime "Warp an evenly spaced descending flow schedule"
  input Integer step "Zero-based boundary index";
  input Integer steps(min=1);
  input Real timeScale(min=0);
  output Real t;
protected
  Real fraction;
algorithm
  assert(steps > 0 and step >= 0 and step <= steps and timeScale > 0, "Invalid flow schedule");
  fraction := (steps-step)/steps;
  t := timeScale*fraction/(1 + (timeScale-1)*fraction);
  annotation(Documentation(info="<html>
<p>Number the boundaries from zero through <code>steps</code>, inclusive. The result descends
from 1 to 0. Both the step count and time scale must be positive. A scale of 1 gives uniform
spacing, while <code>flowTime(1,2,3)</code> gives 0.75.</p>
</html>"));
end flowTime;
