// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package TimeGrid "Output coordinates and periodic event windows"
  import F = Rumoca.DifferentialEquations.FixedStep;
  import T = Rumoca.LinearAlgebra.Transformations;

  function sampleTolerance "Cap the schedule tolerance so near-zero ticks stay distinct"
    input Real first;
    input Real last;
    input Real relative;
    output Real tolerance;
  protected
    Real scale = max(abs(first),abs(last));
  algorithm
    tolerance := min(relative*(1.0+scale),sqrt(2.220446049250313e-16)*scale);
  end sampleTolerance;

  function matches "Unbounded endpoints match only identical coordinates"
    input Real first;
    input Real last;
    input Real relative;
    output Boolean same;
  algorithm
    same := first == last or (T.finite(first) and T.finite(last)
      and abs(first-last) <= sampleTolerance(first,last,relative));
  end matches;

  function localSpacing "Use both sides of a power-of-two boundary, ignoring infinite neighbors"
    input Real before;
    input Real at;
    input Real after;
    output Real spacing;
  algorithm
    spacing := max(if T.finite(before) then F.duration(before,at) else 0.0,
                   if T.finite(after) then F.duration(at,after) else 0.0);
  end localSpacing;

  function withinUlps "Compare two samples using the larger local spacing"
    input Real left;
    input Real leftSpacing;
    input Real right;
    input Real rightSpacing;
    input Real units;
    output Boolean same;
  protected
    Real spacing = max(leftSpacing,rightSpacing);
  algorithm
    same := left == right or (T.finite(left) and T.finite(right) and spacing > 0
      and abs(right-left) <= units*spacing);
  end withinUlps;

  function tickTime "Evaluate a clock from the common-denominator coefficients supplied by the FMU"
    input Real phaseNumerator;
    input Real periodNumerator;
    input Real denominator;
    input Real tick;
    output Real at;
  algorithm
    at := (phaseNumerator+tick*periodNumerator)/denominator;
  end tickTime;

  function precedingTick "Whole intervals from a grid origin with no negative indices"
    input Real at;
    input Real phase;
    input Real period;
    output Real tick;
  algorithm
    tick := max(0,floor(F.duration(phase,at)/period));
  end precedingTick;

  function uncommittedTick "First search candidate, or -1 when tick indices are indistinguishable"
    input Real at;
    input Real phase;
    input Real period;
    input Real committed;
    output Real tick;
  protected
    Real first = committed+1;
  algorithm
    tick := if first > committed then max(precedingTick(at,phase,period),first) else -1;
  end uncommittedTick;

  function nextTick "First later index outside the current event's coincidence window"
    input Real at;
    input Real phase;
    input Real period;
    input Real tick;
    input Real tolerance;
    output Real following;
  algorithm
    following := max(max(floor((at+tolerance-phase)/period)+1,tick+1),0);
  end nextTick;

  function nearestTick "Round a half tick away from zero on either side of the origin"
    input Real at;
    input Real phase;
    input Real period;
    output Real tick;
  protected
    Real span = F.duration(phase,at);
    Real magnitude = F.gridCount(abs(span),period);
  algorithm
    tick := if span < 0 then -magnitude else magnitude;
  end nearestTick;

  function probeResolution "Minimum separation from a clock event for a left-hand sample"
    input Real eventTime;
    input Real tolerance;
    input Real relative;
    output Real resolution;
  protected
    Real clockResolution = relative*(1.0+abs(eventTime));
  algorithm
    resolution := if T.finite(tolerance) and T.finite(clockResolution)
      then max(abs(tolerance),clockResolution) else 0;
  end probeResolution;

  function leftProbe "Probe past the event tolerance or use its immediate predecessor"
    input Real eventTime;
    input Real adjacent;
    input Real resolution;
    output Real at;
  protected
    Real candidate = eventTime-2*resolution;
  algorithm
    at := if T.finite(candidate) and candidate < eventTime
      then min(adjacent,candidate) else adjacent;
  end leftProbe;

  function eventStepCap "Bound an optional trial step in seconds"
    input Real requested;
    output Real cap;
  algorithm
    cap := if T.finite(requested) then min(1.0e-3,max(1.0e-9,abs(requested))) else 1.0e-3;
  end eventStepCap;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.DifferentialEquations.TimeGrid.tickTime\">tickTime</a>
for scheduled samples and
<a href=\"modelica://Rumoca.DifferentialEquations.TimeGrid.leftProbe\">leftProbe</a> for
an observation just before an event. A rounded time close to an event can still count
as coincident, so use the schedule tolerance when distinguishing the two.</p>
</html>"));
end TimeGrid;
