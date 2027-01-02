// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation;
package FMI3 "Numerical composition for FMI 3 Model Exchange and Co-Simulation"
  package ModelExchange "Numerical interface of the lowered hybrid model"
    import F = Rumoca.DifferentialEquations.FixedStep;
    import R = Rumoca.DifferentialEquations.RootLocation;

    partial function GetContinuousStateDerivatives
      extends Rumoca.DifferentialEquations.RightHandSide;
    end GetContinuousStateDerivatives;

    partial function GetEventIndicators "Evaluate the original event indicators at a trial point"
      input Real t(unit="s");
      input Real x[:];
      input Integer count(min=0);
      output Real z[count];
      annotation(Documentation(info="<html>
<p>Implement the callback at a trial time in seconds and a trial state vector. The output
length must match the supplied count. Preserve the indicator order across calls so matching
components can be compared.</p>
</html>"));
    end GetEventIndicators;

    record DiscreteUpdate "Signals returned by one FMI event iteration"
      Boolean discreteStatesNeedUpdate;
      Boolean terminateSimulation;
      Boolean nominalsOfContinuousStatesChanged;
      Boolean valuesOfContinuousStatesChanged;
      Boolean nextEventTimeDefined;
      Real nextEventTime(unit="s");
      annotation(Documentation(info="<html>
<p>Read <code>nextEventTime</code> in seconds only when its definition flag is true. The flag
requesting another discrete update refers to the same physical time. Changes in state values
and changes in their nominal scales are reported separately.</p>
</html>"));
    end DiscreteUpdate;

    function iterationLimit "Bound repeated updates at one physical time"
      output Integer limit;
    algorithm
      limit := 256;
    end iterationLimit;

    function eventIteration "Fold a discrete update into the current Event Mode visit"
      input Boolean previousValuesChanged;
      input Boolean previousNominalsChanged;
      input Boolean discreteStatesNeedUpdate;
      input Boolean terminateSimulation;
      input Boolean valuesOfContinuousStatesChanged;
      input Boolean nominalsOfContinuousStatesChanged;
      output Boolean repeatUpdate;
      output Boolean valuesChanged;
      output Boolean nominalsChanged;
    algorithm
      repeatUpdate := discreteStatesNeedUpdate and not terminateSimulation;
      valuesChanged := previousValuesChanged or valuesOfContinuousStatesChanged;
      nominalsChanged := previousNominalsChanged or nominalsOfContinuousStatesChanged;
    end eventIteration;

    function nextStop "First unresolved time event or experiment stop"
      input Real t;
      input Boolean hasStop;
      input Real stopTime;
      input Boolean hasEvent;
      input Real eventTime;
      output Boolean defined;
      output Real bound;
    protected
      Real margin = F.roundoff(t,0);
      Boolean stopLater = hasStop and F.duration(t,stopTime) > margin;
      Boolean eventLater = hasEvent and F.duration(t,eventTime) > margin;
    algorithm
      defined := stopLater or eventLater;
      bound := if eventLater and (not stopLater or eventTime < stopTime) then eventTime else stopTime;
    end nextStop;

    function reachableBound "Latest endpoint admitted by all current step limits"
      input Real t;
      input Real hardStop "Use the yield point in the absence of a hard stop";
      input Real yieldTime;
      input Boolean hasLimit;
      input Real maxDuration;
      output Real latest;
    algorithm
      latest := eventHorizon(yieldTime,hardStop);
      if hasLimit then
        latest := eventHorizon(latest,F.endpoint(t,maxDuration));
      end if;
    end reachableBound;

    function bindingCoordinate "Snap to the earliest public coordinate within the step margin"
      input Real accepted;
      input Real margin;
      input Real t;
      input Real hardStop "Use the yield point in the absence of a hard stop";
      input Real yieldTime;
      input Boolean hasLimit;
      input Real maxDuration;
      output Boolean matched;
      output Real coordinate;
    protected
      Real limit;
    algorithm
      matched := R.coincides(hardStop,accepted,margin);
      coordinate := hardStop;
      if R.coincides(yieldTime,accepted,margin) and (not matched or yieldTime < coordinate) then
        matched := true;
        coordinate := yieldTime;
      end if;
      if hasLimit then
        limit := F.endpoint(t,maxDuration);
        if R.coincides(limit,accepted,margin) and (not matched or limit < coordinate) then
          matched := true;
          coordinate := limit;
        end if;
      end if;
    end bindingCoordinate;

    function liveBound "Poll-independent lookahead, capped at one scan for time-only indicators"
      input Real t;
      input Real resolution;
      input Boolean scanOnly;
      output Real bound;
      output Boolean resolvable;
    protected
      constant Real horizon = 1e6;
      Real h = if scanOnly then min(resolution,horizon) else horizon;
    algorithm
      bound := F.endpoint(t,h);
      resolvable := not scanOnly or F.duration(t,bound) > F.roundoff(t,h);
    end liveBound;

    function holdsYield "A deferred observation lies strictly inside an accepted interval"
      input Real first;
      input Real last;
      input Real observation;
      output Boolean inside;
    protected
      Real margin = F.roundoff(last,F.duration(first,last));
    algorithm
      inside := F.duration(observation,first) < margin and F.duration(observation,last) > margin;
    end holdsYield;

    function rootAtYield "Resolve a deferred observation or request an indicator probe"
      input Real first;
      input Real last;
      input Real observation;
      input Real left;
      input Real application;
      output Boolean probe;
      output Boolean after;
    protected
      Real margin = F.roundoff(last,F.duration(first,last));
      Real gap = F.duration(observation,application);
    algorithm
      probe := (gap >= 0 and gap <= margin) or (left < observation and observation <= application);
      after := gap > margin;
    end rootAtYield;

    function traceIntervals "Estimate uniform intervals before adding the initial observation"
      input Real first;
      input Real last;
      input Real interval;
      output Real intervals;
    algorithm
      intervals := ceil(abs(F.duration(first,last))/interval);
    end traceIntervals;

    function priorNonpositive "Decode the frozen relation memory of a signed indicator"
      input Real memory;
      output Boolean nonpositive;
    algorithm
      nonpositive := memory > 0.5;
    end priorNonpositive;

    function mergedEventTime "Both coincident event stops must have been reached"
      input Real scheduled;
      input Real pending;
      output Real t;
    algorithm
      t := max(scheduled,pending);
    end mergedEventTime;

    function eventHorizon "Clip a proposed time at a known boundary"
      input Real proposed;
      input Real boundary;
      output Real horizon;
    algorithm
      horizon := min(proposed,boundary);
    end eventHorizon;

    function farFromFold "Diagnose a change well before the active chart loses regularity"
      input Real active;
      input Real reference;
      output Boolean far;
    algorithm
      far := active > Rumoca.DifferentialEquations.Projection.keepThreshold(reference,0.1);
    end farFromFold;

    function stepEventPossible "Can the completed-step callback request Event Mode?"
      input Boolean monitorsIndicators;
      input Boolean switchesCharts;
      output Boolean possible;
    algorithm
      possible := monitorsIndicators or switchesCharts;
    end stepEventPossible;
    annotation(Documentation(info="<html>
<p>Use the derivative and event indicator callbacks at trial states. Keep unresolved time
events separate from the experiment stop. The DiscreteUpdate record reports which values
changed during one event iteration.</p>
</html>"));
  end ModelExchange;

  package CoSimulation "Compose Model Exchange with a numerical solver"
    import T = Rumoca.LinearAlgebra.Transformations;
    import F = Rumoca.DifferentialEquations.FixedStep;
    import E = Rumoca.DifferentialEquations.EmbeddedMethods;

    function communicationPoint "Check the communication point before touching the accepted state"
      input Real acceptedTime(unit="s");
      input Real current(unit="s");
      input Real step(unit="s");
      output Boolean valid;
    algorithm
      valid := T.finite(current) and T.finite(acceptedTime) and T.finite(step)
        and step > 0 and abs(current-acceptedTime) <= 1e-12*max(1.0,max(abs(current),abs(acceptedTime)));
      annotation(Documentation(info="<html>
<p>Supply accepted time, requested start and a positive step in seconds. All three must be
finite. The permitted start discrepancy scales with the larger absolute time, with a minimum
tolerance of 1e−12 s.</p>
</html>"));
    end communicationPoint;

    function canRetry "Only a nonfinite trial without an assertion failure is recoverable"
      input Boolean nonfinite;
      input Boolean assertionFailed;
      output Boolean recoverable;
    algorithm
      recoverable := nonfinite and not assertionFailed;
      annotation(Documentation(info="<html>
<p>The result is true only for a nonfinite trial with no assertion failure. If both flags are
true the assertion takes precedence and the trial cannot be retried.</p>
</html>"));
    end canRetry;

    function substep "Bound an internal trial and preserve the exact host endpoint"
      input Real t(unit="s");
      input Real hardStop(unit="s");
      input Real suggestedStep(unit="s");
      output Real h(unit="s");
      output Real endpoint(unit="s");
      output Boolean last;
      output Boolean advances;
    protected
      Real remaining = F.duration(t,hardStop);
    algorithm
      last := suggestedStep >= remaining;
      h := if last then remaining else suggestedStep;
      endpoint := if last then hardStop else t + h;
      advances := h > 0 and t + h > t and T.finite(endpoint);
    end substep;

    function stageTime "Evaluate endpoint stages at the exact stop of a clipped interval"
      input Real t(unit="s");
      input Real h(unit="s");
      input Real hardStop(unit="s");
      input Real abscissa;
      input Boolean endpointStage;
      input Boolean last;
      output Real atTime(unit="s");
    algorithm
      atTime := if endpointStage and last then hardStop else T.accumulate(t,abscissa,h);
    end stageTime;

    function finishTrial "Publish an accepted substep or restore the start and reduce its size"
      input Real t(unit="s");
      input Real endpoint(unit="s");
      input Real h(unit="s");
      input Boolean last;
      input Boolean failedStage;
      input Real errorNorm;
      input Real exponent;
      input Real safetyFactor;
      input Real lower;
      input Real upper;
      output Boolean accept;
      output Real nextTime(unit="s");
      output Real nextStep(unit="s");
      output Boolean rememberStep "A clipped interval must not replace the last free suggestion";
    protected
      Real factor;
    algorithm
      accept := not failedStage and E.accepted(errorNorm);
      nextTime := if accept then endpoint else t;
      factor := if failedStage then lower else E.stepFactor(errorNorm,exponent,safetyFactor,lower,upper);
      nextStep := T.scaleEntry(h,factor);
      rememberStep := accept and not last;
    end finishTrial;

    function proposeStep "Advance a continuous interval up to the host's next hard boundary"
      input Rumoca.DifferentialEquations.RightHandSide f;
      input Rumoca.DifferentialEquations.AcceptedStep solver;
      input Real t(unit="s");
      input Real x[:];
      input Real suggestedStep(unit="s");
      input Real hardStop(unit="s") "Earlier of the communication endpoint and the next scheduled time event";
      input Real atol[size(x,1)];
      input Real rtol;
      input Integer maxTrials(min=1)=32;
      input Real startDerivative[size(x,1)]=zeros(size(x,1));
      input Boolean reuseStartDerivative=false "The host confirms the previous endpoint, inputs, and event history still match";
      output Real xNext[size(x,1)];
      output Real acceptedTime(unit="s");
      output Real nextStep(unit="s");
      output Real dense[size(x,1),4];
      output Boolean accepted "The candidate advances time and has a usable continuous extension";
      output Real endDerivative[size(x,1)];
      output Boolean endDerivativeAvailable "The solver evaluated the derivative at acceptedTime and xNext";
    protected
      Real bound(unit="s");
      Real endpoint(unit="s");
      Boolean last;
      Boolean advances;
      Real acceptedStep(unit="s");
    algorithm
      xNext := x;
      dense := zeros(size(x,1),4);
      (bound,endpoint,last,advances) := substep(t,hardStop,suggestedStep);
      acceptedTime := t;
      accepted := false;
      endDerivative := zeros(size(x,1));
      endDerivativeAvailable := false;
      nextStep := 0;
      if advances then
        (xNext,acceptedStep,nextStep,dense,endDerivative,endDerivativeAvailable) :=
          solver(f,t,x,bound,atol,rtol,maxTrials,startDerivative,reuseStartDerivative);
        accepted := acceptedStep > 0 and acceptedStep <= bound and t + acceptedStep > t;
        if accepted then
          acceptedTime := if last and acceptedStep == bound then endpoint else min(hardStop,t + acceptedStep);
          endDerivativeAvailable := endDerivativeAvailable and acceptedTime == t + acceptedStep;
        end if;
      end if;
      if not accepted then
        xNext := x;
        dense := zeros(size(x,1),4);
      end if;
      endDerivativeAvailable := accepted and endDerivativeAvailable;
      if not endDerivativeAvailable then
        endDerivative := zeros(size(x,1));
      end if;
      annotation(Inline=true);
    end proposeStep;
    annotation(Documentation(info="<html>
<p>A host communication interval can contain several internal trials. These helpers check the
communication point, bound each substep and decide whether a trial can be retried. A model
assertion failure is not recoverable through a smaller trial step.</p>
</html>"));
  end CoSimulation;

  annotation(Documentation(info="<html><p>The exporter binds the Model Exchange callbacks to the checked hybrid model. The Co-Simulation step receives the current accepted state and the host's next hard boundary. The FMI host checks roots over the dense interval and owns event iteration and state publication.</p>
<p>The host can pass the last stage derivative into the next step when it accepts that exact endpoint with unchanged inputs and event history. A truncated step, event iteration, input update, or state restore invalidates the derivative.</p></html>"));
end FMI3;
