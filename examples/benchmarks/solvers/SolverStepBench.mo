// SPDX-License-Identifier: Apache-2.0
package SolverStepBench "A common compiled step ABI for the stiff work-precision benchmark"
  import DE = Rumoca.DifferentialEquations;

  function stiffRhs
    extends DE.RightHandSide;
  algorithm
    dx := {-1000*(x[1]-cos(t))-sin(t), -x[2]+x[1]-cos(t)};
  end stiffRhs;

  function stiffPartialTime
    extends DE.RightHandSide;
  algorithm
    dx := {-1000*sin(t)-cos(t), sin(t)};
  end stiffPartialTime;

  function stiffJacobian
    extends DE.RightHandSideJacobian;
  algorithm
    jacobian := [-1000,0;1,-1];
  end stiffJacobian;

  function oscillatorRhs
    extends DE.RightHandSide;
  algorithm
    dx := {x[2],-x[1]};
  end oscillatorRhs;

  function oscillatorPartialTime
    extends DE.RightHandSide;
  algorithm
    dx := zeros(size(x,1));
  end oscillatorPartialTime;

  function oscillatorJacobian
    extends DE.RightHandSideJacobian;
  algorithm
    jacobian := [0,1;-1,0];
  end oscillatorJacobian;

  function advance
    input DE.RightHandSide rhs;
    input DE.RightHandSideJacobian jacobian;
    input DE.RightHandSide partialTime;
    input Real method "1 DP, 2 Tsitouras, 3 TR-BDF2, 4 ESDIRK34, 5 Rosenbrock2, 6 BDF, 7 NDF";
    input Real t, h, tolerance, state[2], first[2], reuse;
    input Real historyTimes[5], historyStates[5,2], historySize, order;
    output Real result[7] "State, reached interval, next interval, rate, next order";
  protected
    Real next[2], accepted, suggested, last[2];
    Boolean available;
    Integer nextOrder;
  algorithm
    nextOrder := 1;
    if method == 1 then
      (next,accepted,suggested,,last,available) := DE.DormandPrince.step(
        rhs,t,state,h,fill(tolerance,2),tolerance,
        startDerivative=first,reuseStartDerivative=reuse>0);
    elseif method == 2 then
      (next,accepted,suggested,,last,available) := DE.Tsitouras.step(
        rhs,t,state,h,fill(tolerance,2),tolerance,
        startDerivative=first,reuseStartDerivative=reuse>0);
    elseif method == 3 then
      (next,accepted,suggested,,last,available) := DE.TRBDF2.step(
        rhs,t,state,h,fill(tolerance,2),tolerance,linearize=jacobian,
        startDerivative=first,reuseStartDerivative=reuse>0);
    elseif method == 4 then
      (next,accepted,suggested,,last,available) := DE.ESDIRK34.step(
        rhs,t,state,h,fill(tolerance,2),tolerance,linearize=jacobian,
        startDerivative=first,reuseStartDerivative=reuse>0);
    elseif method == 5 then
      (next,accepted,suggested,,last,available) := DE.Rosenbrock2.step(
        rhs,t,state,h,fill(tolerance,2),tolerance,linearize=jacobian,
        startDerivative=first,reuseStartDerivative=reuse>0,partialTime=partialTime(t,state));
    else
      (next,accepted,suggested,,last,available,nextOrder) := DE.NumericalDifferentiation.step(
        rhs,t,state,h,fill(tolerance,2),tolerance,linearize=jacobian,
        startDerivative=first,reuseStartDerivative=reuse>0,pastTimes=historyTimes,
        pastStates=historyStates,order=integer(order),historyCount=integer(historySize),useNDF=method == 7);
    end if;
    result := {next[1],next[2],accepted,suggested,last[1],last[2],nextOrder};
  end advance;

  partial model Inputs
    input Real method, t, h, tolerance, state[2], first[2], reuse;
    input Real historyTimes[5], historyStates[5,2], historySize, order;
  end Inputs;

  model Stiff
    extends Inputs;
    output Real result[7] = advance(function stiffRhs(),function stiffJacobian(),
      function stiffPartialTime(),method,t,h,tolerance,
      state,first,reuse,historyTimes,historyStates,historySize,order);
  end Stiff;

  model Oscillator
    extends Inputs;
    output Real result[7] = advance(function oscillatorRhs(),function oscillatorJacobian(),
      function oscillatorPartialTime(),method,t,h,tolerance,
      state,first,reuse,historyTimes,historyStates,historySize,order);
  end Oscillator;
end SolverStepBench;
