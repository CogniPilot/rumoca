within ;
package DerivativeTiming "Native CPU timing for isolated linear derivative programs"
  model Scalar
    parameter Real gain = 0.75;
    Real state(start = 0.625, fixed = true);
  equation
    der(state) = -gain * state;
  end Scalar;

  partial model Pointwise
    constant Integer n;
    Real state[n](each start = 0.5, each fixed = true);
  equation
    for i in 1:n loop
      der(state[i]) = 0.625 * state[i] - 0.125;
    end for;
  end Pointwise;

  model Small = Pointwise(n = 8);
  model Short = Pointwise(n = 32);
  model Medium = Pointwise(n = 128);
  model Long = Pointwise(n = 512);
  model Large = Pointwise(n = 2048);
end DerivativeTiming;
