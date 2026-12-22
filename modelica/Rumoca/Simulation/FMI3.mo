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
  end ModelExchange;

  package CoSimulation "Compose Model Exchange with a numerical solver"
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
      Real remaining(unit="s");
      Real bound(unit="s");
      Real acceptedStep(unit="s");
    algorithm
      xNext := x;
      dense := zeros(size(x,1),4);
      remaining := hardStop - t;
      bound := min(suggestedStep,remaining);
      acceptedTime := t;
      accepted := false;
      endDerivative := zeros(size(x,1));
      endDerivativeAvailable := false;
      nextStep := 0;
      if bound > 0 and t + bound > t then
        (xNext,acceptedStep,nextStep,dense,endDerivative,endDerivativeAvailable) :=
          solver(f,t,x,bound,atol,rtol,maxTrials,startDerivative,reuseStartDerivative);
        accepted := acceptedStep > 0 and acceptedStep <= bound and t + acceptedStep > t;
        if accepted then
          acceptedTime := if acceptedStep == remaining then hardStop else min(hardStop,t + acceptedStep);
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
