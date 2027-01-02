within Rumoca.Optimization.Internal;
function boxResidual "Largest independent coordinate projected displacement at x"
  input Real H[:, size(H, 1)];
  input Real g[size(H, 1)];
  input Real lower[size(H, 1)];
  input Real upper[size(H, 1)];
  input Real x[size(H, 1)];
  output Real residual "In the units of x; zero exactly at the optimum";
protected
  Real gradient;
algorithm
  residual := 0.0;
  for i in 1:size(H, 1) loop
    gradient := g[i];
    for j in 1:size(H, 1) loop
      gradient := gradient + H[i, j] * x[j];
    end for;
    residual := max(residual,
      abs(x[i] - min(max(x[i] - gradient / H[i, i], lower[i]), upper[i])));
  end for;
  annotation(Documentation(info="<html>
<p>Each projected coordinate uses the same candidate vector. The result is the largest
absolute change in the units of the decision variables. A variable at a bound can have
zero projected change even with a nonzero gradient.</p>
</html>"));
end boxResidual;
