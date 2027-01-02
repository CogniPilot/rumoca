// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package RootLocation "Scan a continuous extension and refine a bracketed domain change"
  import F = Rumoca.DifferentialEquations.FixedStep;
  import T = Rumoca.LinearAlgebra.Transformations;

  function resolution "Experiment-relative scan spacing with a finite fallback"
    input Real duration;
    input Real fraction;
    input Real maximum;
    input Real fallback;
    output Real spacing;
  algorithm
    spacing := if T.finite(duration) and abs(duration) > 0 then
      min(max(abs(duration)*fraction,2.2250738585072014e-308),maximum) else fallback;
  end resolution;

  function slidingGap "Maximum spacing between consecutive sliding events"
    input Real fraction;
    input Real spacing;
    output Real gap;
  algorithm
    gap := fraction*spacing;
  end slidingGap;

  function tolerance "A location tolerance never exceeds the enclosing scan interval"
    input Real margin;
    input Real spacing;
    output Real limit;
  algorithm
    limit := min(margin,spacing);
  end tolerance;

  function refinementTolerance "Apply a requested accuracy floor only while refining"
    input Real margin;
    input Real spacing;
    input Real minimum;
    output Real limit;
  algorithm
    limit := tolerance(max(margin,minimum),spacing);
  end refinementTolerance;

  function scanDuration "Bound the next scan by both spacing and the remaining interval"
    input Real start;
    input Real last;
    input Real spacing;
    output Real h;
  algorithm
    h := min(F.duration(start,last),spacing);
  end scanDuration;

  function untilEvent "Clip to a scheduled event in the current time coordinates"
    input Real start;
    input Real h;
    input Real eventTime;
    output Real clipped;
  algorithm
    clipped := F.duration(start,min(eventTime,start+h));
  end untilEvent;

  function advancedTime "Land exactly at the final communication point"
    input Real start;
    input Real last;
    input Real h;
    output Real at;
  algorithm
    at := if h == F.duration(start,last) then last else start+h;
  end advancedTime;

  function coincides "Compare a located root with a scheduled event"
    input Real root;
    input Real scheduled;
    input Real margin;
    output Boolean same;
  algorithm
    same := abs(scheduled-root) <= margin;
  end coincides;

  function eventOrder "Allow only rounding-scale inversions of an event and its horizon"
    input Real eventTime;
    input Real horizon;
    input Real tol;
    output Boolean valid;
  protected
    Real margin = max(tol,1.0e-12*(1+max(abs(eventTime),abs(horizon))));
  algorithm
    valid := T.finite(eventTime) and T.finite(horizon) and
      (eventTime <= horizon or eventTime-horizon <= margin);
  end eventOrder;

  function changed "Relative change between two finite runtime values"
    input Real oldValue;
    input Real newValue;
    input Real tol;
    output Boolean significant;
  algorithm
    significant := abs(oldValue-newValue) > abs(tol)*max(1,max(abs(oldValue),abs(newValue)));
  end changed;

  function initialTolerance "Minimum relative resolution of an initial event trace"
    input Real tolerance;
    output Real limit;
  algorithm
    limit := max(tolerance,1.0e-12);
  end initialTolerance;

  function zeroSide "Nonzero indicator on the side selected for an exact root"
    input Boolean positive;
    output Real value;
  algorithm
    value := if positive then 2.220446049250313e-16 else -2.220446049250313e-16;
  end zeroSide;

  function delayDistance "Signed distance from a delayed query to its nearest discontinuity"
    input Real left;
    input Real right;
    input Real orientation;
    output Real value;
  algorithm
    value := orientation*min(left,right);
  end delayDistance;

  function transition "Classify a signed crossing with the host's signed-zero convention"
    input Real oldValue;
    input Real newValue;
    input Real tol;
    input Boolean signChanged;
    output Boolean crossed;
    output Real postRoot;
  algorithm
    crossed := if abs(oldValue) > tol then abs(newValue) <= tol or signChanged
               else abs(newValue) > tol and signChanged;
    postRoot := if abs(newValue) > tol then newValue else -oldValue;
  end transition;

  function bracket "Bisection budget and initial width schedule with minmax slack"
    input Real low;
    input Real high;
    input Real tol;
    input Integer slack;
    output Real schedule;
    output Integer bound;
  protected
    Real width = high-low;
  algorithm
    schedule := tol;
    bound := slack;
    // 2100 doublings span the positive finite binary64 range.
    for i in 1:2100 loop
      if schedule < width then
        schedule := 2*schedule;
        bound := bound+1;
      else
        break;
      end if;
    end for;
    for i in 1:slack loop
      schedule := 2*schedule;
    end for;
  end bracket;

  function located "Check bracket width against the requested tolerance"
    input Real low;
    input Real high;
    input Real tol;
    output Boolean done;
  algorithm
    done := high-low <= tol;
  end located;

  function crossing "Illinois-weighted secant fraction with a midpoint fallback"
    input Real atLow;
    input Real atHigh;
    input Real lowWeight;
    input Real highWeight;
    output Real fraction;
  protected
    Real left = lowWeight*abs(atLow);
    Real total = left+highWeight*abs(atHigh);
  algorithm
    fraction := if total > 0 and T.finite(total) then left/total else 0.5;
  end crossing;

  function followsChord "Prefer indicators that move at both ends of the bracket"
    input Real low;
    input Real high;
    input Real trial;
    input Real atLow;
    input Real atHigh;
    input Real value;
    output Boolean follows;
  protected
    Real fraction = (trial-low)/(high-low);
    Real change = atHigh-atLow;
  algorithm
    follows := abs(value-atLow) >= 0.25*abs(fraction*change) and
               abs(value-atHigh) >= 0.25*abs((1-fraction)*change);
  end followsChord;

  function earlier "Accumulate the earliest chord estimate and the earliest of all indicators"
    input Real least;
    input Real smooth;
    input Real fraction;
    input Boolean follows;
    output Real earliest;
    output Real following;
  algorithm
    earliest := min(least,fraction);
    following := if follows then min(smooth,fraction) else smooth;
  end earlier;

  function preferred "Choose the earliest smooth crossing when there is one"
    input Real earliest;
    input Real following;
    output Real fraction;
  algorithm
    fraction := if following <= 1 then following else earliest;
  end preferred;

  function trial "Project the secant onto the minmax interval around the midpoint"
    input Real low;
    input Real high;
    input Real tol;
    input Real schedule;
    input Real fraction;
    output Real candidate;
    output Boolean interior;
  protected
    Real width = high-low;
    Real middle = low+0.5*width;
    Real secant = min(max(low+width*fraction,low+0.5*tol),high-0.5*tol);
    Real radius = max(0.5*schedule-0.5*width,0.0);
  algorithm
    candidate := if secant-middle > radius then middle+radius else
      if middle-secant > radius then middle-radius else secant;
    if not (low < candidate and candidate < high) then
      candidate := middle;
    end if;
    interior := low < candidate and candidate < high;
  end trial;

  function narrow "Halve the held weight only on consecutive moves at the opposite end"
    input Real lowWeight;
    input Real highWeight;
    input Real schedule;
    input Boolean entered;
    input Boolean repeated;
    output Real left;
    output Real right;
    output Real nextSchedule;
  algorithm
    left := if not entered then 1 else if repeated then 0.5*lowWeight else lowWeight;
    right := if entered then 1 else if repeated then 0.5*highWeight else highWeight;
    nextSchedule := 0.5*schedule;
  end narrow;

  function window "Apply simultaneous crossings no later than the scan coordinate"
    input Real low;
    input Real tol;
    input Real upper;
    output Real at;
  algorithm
    at := min(low+tol,upper);
  end window;

  function grid "Reject unrepresentable scan steps before sampling the extension"
    input Real first;
    input Real last;
    input Real spacing;
    output Real count;
    output Boolean validInterval;
    output Boolean representable;
  protected
    Real width = last-first;
    Real step;
  algorithm
    validInterval := width > 0 and T.finite(width);
    count := if validInterval and spacing > 0 then ceil(width/spacing) else 0;
    // Every integer through 2^53 is exactly representable in binary64.
    representable := count >= 1 and count <= 9007199254740992.0;
    if representable then
      step := width/count;
      representable := step > 0 and step <= spacing+F.roundoff(first,step)
        and first+step > first and last-step < last;
    end if;
  end grid;

  function samplePoint "Every interior gap must satisfy the original spacing bound"
    input Real first;
    input Real last;
    input Real spacing;
    input Real index;
    input Real count;
    input Real previous;
    output Real at;
    output Boolean valid;
  protected
    Real gap;
  algorithm
    at := first+(last-first)*(index/count);
    gap := at-previous;
    valid := at > previous and at < last and gap <= spacing+F.roundoff(previous,gap);
  end samplePoint;

  function agreement "Endpoint agreement in the common nominal coordinates"
    input Real nominal;
    input Real expected;
    input Real actual;
    input Real atol;
    input Real rtol;
    output Real bound;
    output Boolean agrees;
  algorithm
    bound := max(atol,rtol*max(max(nominal,abs(expected)),abs(actual)));
    agrees := abs(expected-actual) <= bound;
  end agreement;
  annotation(Documentation(info="<html>
<p>Scan the continuous extension of one smooth step to bracket a change.
<a href=\"modelica://Rumoca.DifferentialEquations.RootLocation.crossing\">crossing</a>
suggests a fraction within the bracket and
<a href=\"modelica://Rumoca.DifferentialEquations.RootLocation.located\">located</a>
checks its width. Closely spaced crossings can lie between samples, so choose the scan
spacing separately from the refinement tolerance.</p>
</html>"));
end RootLocation;
