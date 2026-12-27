package SolverBench "Work-precision problems for the Modelica-defined solvers"
  import DE = Rumoca.DifferentialEquations;

  function decayRhs "x' = -x"
    extends DE.RightHandSide;
  algorithm
    dx := -x;
  end decayRhs;

  function oscillatorRhs "Harmonic oscillator"
    extends DE.RightHandSide;
  algorithm
    dx := {x[2], -x[1]};
  end oscillatorRhs;

  function arenstorfRhs "Restricted three-body problem (Arenstorf orbit), x = {u1, u2, u1', u2'}"
    extends DE.RightHandSide;
  protected
    constant Real mu = 0.012277471;
    constant Real nu = 1 - mu;
    Real d1, d2;
  algorithm
    d1 := ((x[1] + mu)^2 + x[2]^2)^1.5;
    d2 := ((x[1] - nu)^2 + x[2]^2)^1.5;
    dx := {x[3], x[4],
      x[1] + 2*x[4] - nu*(x[1] + mu)/d1 - mu*(x[1] - nu)/d2,
      x[2] - 2*x[3] - nu*x[2]/d1 - mu*x[2]/d2};
  end arenstorfRhs;

  function vanderpolRhs "Van der Pol, mu = 1"
    extends DE.RightHandSide;
  algorithm
    dx := {x[2], (1 - x[1]^2)*x[2] - x[1]};
  end vanderpolRhs;

  function integrateDP54 "Dormand-Prince 5(4) from t0 to tEnd, repeated, in at most maxSteps accepted steps in all"
    input DE.RightHandSide f;
    input Real x0[:];
    input Real t0;
    input Real tEnd;
    input Real rtol;
    input Real atol;
    input Integer repeats = 1 "Whole solves, each accumulated into the result, so a timing sample holds them all";
    input Integer maxSteps = 10000000;
    output Real x[size(x0, 1)] "Mean end state over the repeats";
    output Real steps "Mean accepted steps over the repeats";
  protected
    Real t, h, accepted, suggested;
    Integer done;
    Real state[size(x0, 1)];
    Real total[size(x0, 1)];
    Real next[size(x0, 1)];
    Real dense[size(x0, 1), 4];
  algorithm
    assert(repeats >= 1, "repeats must be positive");
    total := zeros(size(x0, 1));
    state := x0;
    t := t0;
    h := (tEnd - t0)*1e-3;
    steps := 0;
    done := 0;
    // One loop over every repeat's steps: a solve that reaches tEnd adds its
    // end state to the total and the next starts again from x0.
    for k in 1:maxSteps loop
      if t >= tEnd then
        total := total + state;
        done := done + 1;
        if done >= repeats then
          break;
        end if;
        state := x0;
        t := t0;
        h := (tEnd - t0)*1e-3;
      end if;
      (next, accepted, suggested, dense) := DE.DormandPrince.step(f, t, state, min(h, tEnd - t), fill(atol, size(x0, 1)), rtol);
      assert(accepted > 0, "no trial accepted at t = " + String(t));
      state := next;
      t := t + accepted;
      h := suggested;
      steps := steps + 1;
    end for;
    assert(done >= repeats, "maxSteps reached before every repeat reached tEnd");
    x := total/repeats;
    steps := steps/repeats;
  end integrateDP54;

  partial model Problem "One solve at initialization, held as parameters solved there"
    constant Integer n;
    parameter Real rtol = 1e-6;
    parameter Real atol = rtol;
    parameter Integer repeats = 1 "Solves per timing sample";
    parameter Real x[n](each fixed = false);
    parameter Real steps(fixed = false);
    Real y "Keeps one continuous variable";
    output Real result[n] = x "The solved state, reported";
    output Real resultSteps = steps;
  equation
    der(y) = 0;
    annotation(experiment(StartTime = 0, StopTime = 1e-9));
  end Problem;

  model Decay "x' = -x, x(0) = 1, to t = 10; exact exp(-10)"
    extends Problem(n = 1);
  initial equation
    (x, steps) = integrateDP54(function decayRhs(), {1}, 0, 10, rtol, atol, repeats);
    y = 0;
  end Decay;

  model Oscillator "x'' = -x, x(0) = 1, x'(0) = 0, to t = 10; exact {cos 10, -sin 10}"
    extends Problem(n = 2);
  initial equation
    (x, steps) = integrateDP54(function oscillatorRhs(), {1, 0}, 0, 10, rtol, atol, repeats);
    y = 0;
  end Oscillator;

  model Arenstorf "One period of the Arenstorf orbit; exact: the start value"
    extends Problem(n = 4);
  initial equation
    (x, steps) = integrateDP54(function arenstorfRhs(), {0.994, 0, 0, -2.00158510637908252240537862224},
      0, 17.0652165601579625588917206249, rtol, atol, repeats);
    y = 0;
  end Arenstorf;

  model VanDerPol "mu = 1, x(0) = {2, 0}, to t = 20; reference by two methods at tight tolerance"
    extends Problem(n = 2);
  initial equation
    (x, steps) = integrateDP54(function vanderpolRhs(), {2, 0}, 0, 20, rtol, atol, repeats);
    y = 0;
  end VanDerPol;

  model Baseline "The same model shape without a solve, for the timing baseline"
    extends Problem(n = 4);
  initial equation
    x = zeros(4);
    steps = 0;
    y = 0;
  end Baseline;
end SolverBench;
