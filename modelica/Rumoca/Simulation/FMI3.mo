// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation;
package FMI3 "Numerical composition for FMI 3 Model Exchange and Co-Simulation"
  package ModelExchange "Numerical interface of the lowered hybrid model"
    partial function GetContinuousStateDerivatives
      extends Rumoca.DifferentialEquations.RightHandSide;
    end GetContinuousStateDerivatives;

    partial function GetEventIndicators "Evaluate the original event indicators at a trial point"
      input Real t(unit="s");
      input Real x[:];
      input Integer count(min=0);
      output Real z[count];
    end GetEventIndicators;

    record DiscreteUpdate "Signals returned by one FMI event iteration"
      Boolean discreteStatesNeedUpdate;
      Boolean terminateSimulation;
      Boolean nominalsOfContinuousStatesChanged;
      Boolean valuesOfContinuousStatesChanged;
      Boolean nextEventTimeDefined;
      Real nextEventTime(unit="s");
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
    end communicationPoint;

    function canRetry "Only a nonfinite trial without an assertion failure is recoverable"
      input Boolean nonfinite;
      input Boolean assertionFailed;
      output Boolean recoverable;
    algorithm
      recoverable := nonfinite and not assertionFailed;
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
  end CoSimulation;

  annotation(Documentation(info="<html><p>The exporter binds the Model Exchange callbacks to the checked hybrid model. The Co-Simulation step receives the current accepted state and the host's next hard boundary. The FMI host checks roots over the dense interval and owns event iteration and state publication.</p>
<p>The host can pass the last stage derivative into the next step when it accepts that exact endpoint with unchanged inputs and event history. A truncated step, event iteration, input update, or state restore invalidates the derivative.</p></html>"));
end FMI3;
