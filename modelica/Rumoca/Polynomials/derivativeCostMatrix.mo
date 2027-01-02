within Rumoca.Polynomials;
function derivativeCostMatrix
  "Integral quadratic cost matrix for a polynomial derivative"
  input Integer coefficientCount(min=1);
  input Integer derivativeOrder(min=0);
  input Real intervalLength(min=0.0);
  output Real cost[coefficientCount, coefficientCount];
protected
  Integer leftPower;
  Integer rightPower;
  Integer exponent;
algorithm
  cost := zeros(coefficientCount, coefficientCount);
  for row in 1:coefficientCount loop
    leftPower := row - 1;
    for column in 1:coefficientCount loop
      rightPower := column - 1;
      if leftPower >= derivativeOrder and rightPower >= derivativeOrder then
        exponent := leftPower + rightPower - 2 * derivativeOrder + 1;
        cost[row, column] :=
          Polynomials.fallingFactorial(leftPower, derivativeOrder)
          * Polynomials.fallingFactorial(rightPower, derivativeOrder)
          * intervalLength^exponent / exponent;
      end if;
    end for;
  end for;
  annotation(Documentation(info="<html>
<p>Multiply the returned matrix on the left and right by the transposed coefficient
vector and the coefficient vector respectively. The result integrates the squared
derivative from zero to the interval length. For <code>p(t) = 1 + 2t</code>, the first
derivative is 2, so the cost over three seconds is 12 in squared derivative units
times seconds.</p>
</html>"));
end derivativeCostMatrix;
