// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
model FMI3Tests "Event iteration and communication intervals shared by FMI hosts"
  import ME = Rumoca.Simulation.FMI3.ModelExchange;
  import CS = Rumoca.Simulation.FMI3.CoSimulation;
  function rk4Interval "Midpoint and durations for the independent ME conformance integrator"
    input Real first;
    input Real last;
    output Real h;
    output Real halfStep;
    output Real midpoint;
  algorithm
    h := last-first;
    halfStep := 0.5*h;
    midpoint := first+halfStep;
  end rk4Interval;

  function rk4Endpoint "One component of the test integrator's classical four-stage step"
    input Real y;
    input Real h;
    input Real k1;
    input Real k2;
    input Real k3;
    input Real k4;
    output Real endpoint;
  algorithm
    endpoint := y + h/6*(k1+2*k2+2*k3+k4);
  end rk4Endpoint;

  function samplePosition "Unclipped coordinate in a positive test interval"
    input Real first;
    input Real t;
    input Real h;
    output Real theta;
  algorithm
    theta := (t-first)/h;
  end samplePosition;

  function sampleHermite "Independent cubic sampler and deliberately degraded control"
    input Real theta;
    input Real h;
    input Real y0;
    input Real f0;
    input Real y1;
    input Real f1;
    input Boolean linear;
    output Real y;
  protected
    Real t2 = theta*theta;
    Real t3 = t2*theta;
  algorithm
    if linear then
      y := y0+theta*(y1-y0);
    else
      y := (2*t3-3*t2+1)*y0 + (t3-2*t2+theta)*h*f0
         + (-2*t3+3*t2)*y1 + (t3-t2)*h*f1;
    end if;
  end sampleHermite;

  function check
    input Real t;
    output Boolean valid;
  protected
    Boolean again, values, nominals, last, advances, accepted, remember;
    Real h, endpoint, nextTime, proposal;
  algorithm
    (again,values,nominals) := ME.eventIteration(false,false,true,false,true,false);
    valid := ME.iterationLimit() > 0 and again and values and not nominals;
    (again,values,nominals) := ME.eventIteration(values,nominals,true,true,false,true);
    valid := valid and not again and values and nominals;
    (last,endpoint) := ME.nextStop(t,true,t+1,true,t);
    valid := valid and last and endpoint == t+1;
    (last,endpoint) := ME.nextStop(t,false,t,true,t+0.25);
    valid := valid and last and endpoint == t+0.25;
    (last,endpoint) := ME.nextStop(t,true,t,false,t);
    valid := valid and not last;
    valid := valid and ME.reachableBound(t,t+1,t+2,true,0.25) == t+0.25
      and ME.reachableBound(t,t+1,t+2,false,0) == t+1;
    (last,endpoint) := ME.bindingCoordinate(t+1,0.25,t,t+1.25,t+1,true,0.875);
    valid := valid and last and endpoint == t+0.875;
    (last,endpoint) := ME.bindingCoordinate(t+1,0.125,t,t+2,t+3,false,0);
    valid := valid and not last;
    (endpoint,advances) := ME.liveBound(t,0.125,true);
    valid := valid and advances and endpoint == t+0.125 and ME.holdsYield(t,t+1,t+0.5)
      and not ME.holdsYield(t,t+1,t+1);
    (last,advances) := ME.rootAtYield(t,t+1,t+0.5,t+0.25,t+0.75);
    valid := valid and last and advances and ME.traceIntervals(t,t+1,0.375) == 3
      and ME.mergedEventTime(t+1,t) == t+1 and not ME.priorNonpositive(0.5)
      and ME.priorNonpositive(1);
    valid := valid and ME.eventHorizon(t+2,t+1) == t+1 and ME.farFromFold(0.2,1)
      and not ME.farFromFold(0.1,1) and not ME.stepEventPossible(false,false)
      and ME.stepEventPossible(true,false) and ME.stepEventPossible(false,true);
    (h,proposal,endpoint) := rk4Interval(t,t+1);
    valid := valid and h == 1 and proposal == 0.5 and endpoint == t+0.5
      and rk4Endpoint(t,h,1,1,1,1) == t+1 and samplePosition(t,t+0.5,h) == 0.5
      and sampleHermite(0.5,h,0,0,1,3,false) == 0.125
      and sampleHermite(0.5,h,0,0,1,3,true) == 0.5;
    valid := valid and CS.communicationPoint(t,t,1) and not CS.communicationPoint(t,t,0)
      and not CS.communicationPoint(t,t+0.01,1) and CS.canRetry(true,false)
      and not CS.canRetry(true,true) and not CS.canRetry(false,false);
    (h,endpoint,last,advances) := CS.substep(t,t+1,2);
    valid := valid and last and advances and h == 1 and endpoint == t+1
      and CS.stageTime(t,h,endpoint,0.5,false,last) == t+0.5
      and CS.stageTime(t,h,endpoint,1,true,last) == endpoint;
    (accepted,nextTime,proposal,remember) := CS.finishTrial(t,endpoint,h,last,false,0,-0.2,0.9,0.25,4);
    valid := valid and accepted and nextTime == endpoint and proposal == 4 and not remember;
    (h,endpoint,last,advances) := CS.substep(t,t+1,0.5);
    (accepted,nextTime,proposal,remember) := CS.finishTrial(t,endpoint,h,last,true,0,-0.2,0.9,0.25,4);
    valid := valid and advances and not last and not accepted and nextTime == t
      and proposal == 0.125 and not remember;
    (accepted,nextTime,proposal,remember) := CS.finishTrial(t,endpoint,h,last,false,2,-0.2,0.9,0.25,4);
    valid := valid and not accepted and nextTime == t and proposal < h and not remember;
    (accepted,nextTime,proposal,remember) := CS.finishTrial(t,endpoint,h,last,false,1,-0.2,0.9,0.25,4);
    valid := valid and accepted and nextTime == endpoint and remember;
    (h,endpoint,last,advances) := CS.substep(1,2,1e-20);
    valid := valid and not advances;
  end check;
  Boolean policiesValid = check(1.0);
equation
  assert(policiesValid, "Model Exchange updates and Co-Simulation commit and retry rules");
  annotation(Documentation(info="<html>
<p>Exercise event iteration separately from communication steps. The test helpers include an
independent four-stage update and a cubic sampler so the interval and sample calculations can
be checked against explicit reference expressions.</p>
</html>"));
end FMI3Tests;
