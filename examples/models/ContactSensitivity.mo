// SPDX-License-Identifier: Apache-2.0
within;
package ContactSensitivity "A damped compliant contact inside a single 20 ms control interval"
  import E = Rumoca.DifferentialEquations.EventSensitivity;

  constant Real period(unit="s") = 0.020;
  constant Real k(unit="1/s2") = 90000 "Stiffness per unit mass";
  constant Real b(unit="1/s") = 120 "Damping per unit mass";

  function flight "Free motion of a gravity-compensated vertical mass"
    input Real duration(unit="s");
    output Real transition[2,2] "Maps gap and vertical velocity";
  algorithm
    transition := [1,duration;0,1];
    annotation(Documentation(info="<html><p>Advance a gap in metres and a constant vertical velocity in metres per second by multiplying their column vector by this transition matrix. Supply duration in seconds.</p></html>"));
  end flight;

  function loaded "Exact motion while the damper and spring exert a compressive force"
    input Real duration(unit="s");
    output Real transition[2,2] "Maps gap and vertical velocity";
  protected
    Real decay, omega, c, s;
  algorithm
    decay := b/2;
    omega := sqrt(k-decay^2);
    c := cos(omega*duration);
    s := sin(omega*duration)/omega;
    transition := exp(-decay*duration)*[c+decay*s,s;-k*s,c-decay*s];
    annotation(Documentation(info="<html><p>Map gap and velocity through a duration in seconds under spring and damper forces. This transition assumes underdamping and applies only during compressive contact.</p></html>"));
  end loaded;

  function release "Refine the Hermite guard against the actual loaded trajectory"
    input Real incoming(unit="m/s");
    input Real duration(unit="s") "Time remaining after touchdown";
    output Real elapsed(unit="s") "Loaded duration";
  protected
    Real lo, hi, lower[2], upper[2], state[2], offset, rate;
    Real force[2], slope[2], residual;
    Integer surface;
    Boolean regular;
  algorithm
    // Use the first compressive lobe only. The force has crossed zero
    // by half a damped period, before the spring returns to zero length.
    lo := 0;
    hi := min(duration,acos(-1)/sqrt(k-(b/2)^2));
    lower := {0,incoming};
    upper := loaded(hi)*lower;
    assert(-k*upper[1]-b*upper[2] < 0,"Example requires release before the control boundary");
    force := {-k*lower[1]-b*lower[2],-k*upper[1]-b*upper[2]};
    slope := {-k*lower[2],-k*upper[2]} - b*force;
    (offset,surface,rate,regular) := E.firstCrossing(hi,
      [force[1],force[2]],[slope[1],slope[2]],1e-14,1e-12,1e-8);
    assert(regular and surface == 1 and rate < 0,"Expected an isolated unloading event");
    elapsed := offset;
    for trial in 1:56 loop
      state := loaded(elapsed)*{0,incoming};
      residual := -k*state[1]-b*state[2];
      rate := -k*state[2]-b*residual;
      if abs(residual) <= 1e-9 then
        assert(rate < -1e-8,"Release must be transverse");
        return;
      elseif residual > 0 then
        lo := elapsed;
      else
        hi := elapsed;
      end if;
      offset := if trial <= 8 and rate < 0 then elapsed-residual/rate else lo;
      elapsed := if offset > lo and offset < hi then offset else (lo+hi)/2;
    end for;
    assert(false,"The localized release failed the physical force check");
    annotation(Documentation(info="<html><p>Return seconds from touchdown to loss of compression. The incoming velocity is negative on approach. The first force zero must occur within the remaining duration and have a negative crossing rate.</p></html>"));
  end release;

  function clearFlight "Certify that no contact can start during this interval"
    input Real gap(unit="m"), speed(unit="m/s");
    output Boolean clear;
  algorithm
    clear := E.guardHorizon(period,gap,max(0,-speed),0,1e-12) >= period and gap+speed*period > 0;
    annotation(Documentation(info="<html><p>Test whether a positive gap in metres stays clear of the surface for the full sample period. A negative speed in metres per second closes the gap.</p></html>"));
  end clearFlight;

  function flightTrace "Advance free flight and mark both event times absent at the clock"
    input Real gap(unit="m"), speed(unit="m/s");
    output Real trace[4];
  algorithm
    trace := {gap+period*speed,speed,period,period};
    annotation(Documentation(info="<html><p>For a contact-free interval, return the final gap and speed. Both event entries equal the sample period in seconds to mark absent events.</p></html>"));
  end flightTrace;

  function rollout "Advance to both events, then continue to the fixed control clock"
    input Real gap(unit="m") "Positive above the surface";
    input Real speed(unit="m/s") "Negative on approach";
    output Real sampleAtClock[4] "Final gap, final speed, touchdown and release times";
  protected
    Real touchdown, rate, duration, lifted[2], finalState[2];
    Integer surface;
    Boolean regular;
  algorithm
    if clearFlight(gap,speed) then
      sampleAtClock := flightTrace(gap,speed);
    else
      (touchdown,surface,rate,regular) := E.firstCrossing(period,
        [gap,gap+period*speed],[speed,speed],1e-15,1e-12,1e-8);
      assert(regular and surface == 1 and rate < 0,"Expected an isolated touchdown");
      duration := release(speed,period-touchdown);
      lifted := loaded(duration)*{0,speed};
      finalState := flight(period-touchdown-duration)*lifted;
      sampleAtClock := {finalState[1],finalState[2],touchdown,touchdown+duration};
    end if;
    annotation(Documentation(info="<html><p>Start above the surface with gap in metres and signed speed in metres per second. Read final gap, final speed and two event times in seconds. A contact must finish before the sampling clock.</p></html>"));
  end rollout;

  function push "One forward sensitivity through the two mode changes"
    input Real speed(unit="m/s");
    input Real trace[4];
    input Real direction[2] "Initial gap and velocity tangents";
    output Real tangent[4] "Final state and event-time tangents";
  protected
    Real before[2], after[2], leaving[2], outgoing[2], atClock[2], dtOn, dtOff;
  algorithm
    before := flight(trace[3])*direction;
    if trace[3] >= period then
      tangent := {before[1],before[2],0,0};
    else
      (after,dtOn) := E.forward(before,before[1],{0,-b*speed},speed,true);
      leaving := loaded(trace[4]-trace[3])*after;
      // At release the force vanishes, hence the vector field is continuous.
      (outgoing,dtOff) := E.forward(leaving,-k*leaving[1]-b*leaving[2],
        {0,0},-k*trace[2],true);
      atClock := flight(period-trace[4])*outgoing;
      tangent := {atClock[1],atClock[2],dtOn,dtOff};
    end if;
    annotation(Documentation(info="<html><p>Propagate a direction in initial gap and velocity through a recorded rollout. The four tangents include the two changes in event time as well as the changes in the sampled state.</p></html>"));
  end push;

  function pull "Reverse the same transitions with a loss on state and both event times"
    input Real speed(unit="m/s");
    input Real trace[4], seed[4];
    output Real gradient[2] "Loss derivatives with respect to initial gap and speed";
  protected
    Real outgoing[2], after[2], onBar, offBar;
  algorithm
    if trace[3] >= period then
      gradient := transpose(flight(period))*seed[1:2];
    else
      outgoing := transpose(flight(period-trace[4]))*seed[1:2];
      offBar := E.guardAdjoint(outgoing,{0,0},-k*trace[2],true,seed[4]);
      after := transpose(loaded(trace[4]-trace[3]))*(outgoing + offBar*{-k,-b});
      onBar := E.guardAdjoint(after,{0,-b*speed},speed,true,seed[3]);
      gradient := transpose(flight(trace[3]))*(after + {onBar,0});
    end if;
    annotation(Documentation(info="<html><p>Propagate weights on the sampled gap, velocity and event times back to the two initial conditions. Use the trace from the same rollout so both mode changes occur at the recorded times.</p></html>"));
  end pull;

  model Comparison "Relocate both events independently in every finite-difference run"
    parameter Real gap(unit="m") = 0.004;
    parameter Real speed(unit="m/s") = -1;
    parameter Real dg(unit="m") = 1e-6;
    parameter Real dv(unit="m/s") = 1e-5;
    parameter Real seed[4] = {1,0.01,0.2,-0.1};
    Real trace[4], fromGap[4], fromSpeed[4], fdGap[4], fdSpeed[4];
    Real gradient[2], fdGradient[2], frozen[2];
  equation
    trace = rollout(gap,speed);
    fromGap = push(speed,trace,{1,0});
    fromSpeed = push(speed,trace,{0,1});
    gradient = pull(speed,trace,seed);
    fdGap = (rollout(gap+dg,speed) - rollout(gap-dg,speed))/(2*dg);
    fdSpeed = (rollout(gap,speed+dv) - rollout(gap,speed-dv))/(2*dv);
    fdGradient = {seed*fdGap,seed*fdSpeed};
    frozen = flight(period-trace[4])*loaded(trace[4]-trace[3])*flight(trace[3])*{1,0};
    assert(max(abs(fromGap-fdGap)) < 1e-7 and max(abs(fromSpeed-fdSpeed)) < 1e-7,
      "Fixed-clock state and event-time derivatives must agree with re-localization");
    assert(max(abs(gradient-fdGradient)) < 1e-7 and
      max(abs(gradient-{seed*fromGap,seed*fromSpeed})) < 1e-10,
      "Reverse, forward and finite-difference derivatives must agree");
    annotation(experiment(StopTime=0.02, Interval=0.02),
      Documentation(info="<html><p>Compare derivatives of the final gap, speed and event times with finite differences. Each perturbation relocates touchdown and release within the same 20 ms interval.</p></html>"));
  end Comparison;
  annotation(Documentation(info="<html><p>Compare forward and reverse sensitivities of a gravity-compensated mass during a 20 ms interval. Run Comparison with Rumoca.DifferentialEquations.EventSensitivity available. The contact example assumes isolated touchdown and release before the interval ends.</p></html>"));
end ContactSensitivity;
