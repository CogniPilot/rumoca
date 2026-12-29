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

  function precedingTick "Whole intervals from a grid origin with no negative indices"
    input Real at;
    input Real phase;
    input Real period;
    output Real tick;
  algorithm
    tick := max(0,floor(F.duration(phase,at)/period));
  end precedingTick;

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
end TimeGrid;
