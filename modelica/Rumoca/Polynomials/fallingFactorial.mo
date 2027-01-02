within Rumoca.Polynomials;
function fallingFactorial "n*(n-1)*...*(n-order+1)"
  input Integer n(min=0);
  input Integer order(min=0);
  output Real value;
algorithm
  value := 1.0;
  if order > n then
    value := 0.0;
  else
    for factorIndex in 0:order - 1 loop
      value := value * (n - factorIndex);
    end for;
  end if;
  annotation(Documentation(info="<html>
<p>In a power series this is the multiplier on a degree <code>n</code> term after
differentiation. Order zero returns 1 and orders greater than <code>n</code> return 0.
Differentiating a cubic twice gives the multiplier 6.</p>
</html>"));
end fallingFactorial;
