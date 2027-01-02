model FmiTensorDecay
  output Real x[2](each start = 1.0);
equation
  der(x) = {-0.5 * x[1], -x[2]};
  annotation(Documentation(info="<html><p>Two independent outputs start at one and decay at rates of 0.5 and 1 per second. At one second expect approximately 0.60653 and 0.36788, in that order. Use the pair to check array ordering across an interface.</p></html>"));
end FmiTensorDecay;
