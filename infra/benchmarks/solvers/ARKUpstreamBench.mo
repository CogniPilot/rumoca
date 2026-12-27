// SPDX-License-Identifier: Apache-2.0
package ARKUpstreamBench "Identical partitioned problem for the upstream ARK comparison"
  import DE = Rumoca.DifferentialEquations;
  import ARK = Rumoca.DifferentialEquations.SundialsARK;

  function slow
    extends DE.RightHandSide;
  algorithm
    dx := {-sin(t), x[1]-cos(t)-x[2]};
  end slow;

  function stiff
    extends DE.RightHandSide;
  algorithm
    dx := {-1000*(x[1]-cos(t)), 0};
  end stiff;

  function jacobian
    extends DE.RightHandSideJacobian;
  algorithm
    jacobian := [-1000,0;0,0];
  end jacobian;

  function compareStep
    input Real method, t, h, tolerance, x[2], fixed;
    output Real result[6] "State, accepted and suggested durations, embedded error";
  protected
    Real endpoint[2], error[2], accepted, suggested;
    Boolean valid;
  algorithm
    error := zeros(2);
    if method == 1 then
      if fixed > 0 then
        (endpoint,error,valid) := DE.AdditiveRungeKutta.trial(
          function slow(),function stiff(),t,x,h,jacobian(t,x),fill(tolerance,2),
          ARK.GKC21.eA,ARK.GKC21.iA,ARK.GKC21.eC,ARK.GKC21.iC,
          ARK.GKC21.eB,ARK.GKC21.iB,ARK.GKC21.eB-ARK.GKC21.eD,ARK.GKC21.iB-ARK.GKC21.iD);
        accepted := if valid then h else 0;
        suggested := h;
      else
        (endpoint,accepted,suggested) := ARK.GKC21.step(function slow(),t,x,h,fill(tolerance,2),
          tolerance,implicitRhs=function stiff(),linearize=function jacobian());
      end if;
    elseif method == 2 then
      if fixed > 0 then
        (endpoint,error,valid) := DE.AdditiveRungeKutta.trial(
          function slow(),function stiff(),t,x,h,jacobian(t,x),fill(tolerance,2),
          ARK.ARS222.eA,ARK.ARS222.iA,ARK.ARS222.eC,ARK.ARS222.iC,
          ARK.ARS222.eB,ARK.ARS222.iB,ARK.ARS222.eB-ARK.ARS222.eD,ARK.ARS222.iB-ARK.ARS222.iD);
        accepted := if valid then h else 0;
        suggested := h;
      else
        (endpoint,accepted,suggested) := ARK.ARS222.step(function slow(),t,x,h,fill(tolerance,2),
          tolerance,implicitRhs=function stiff(),linearize=function jacobian());
      end if;
    elseif method == 3 then
      if fixed > 0 then
        (endpoint,error,valid) := DE.AdditiveRungeKutta.trial(
          function slow(),function stiff(),t,x,h,jacobian(t,x),fill(tolerance,2),
          ARK.SSP312.eA,ARK.SSP312.iA,ARK.SSP312.eC,ARK.SSP312.iC,
          ARK.SSP312.eB,ARK.SSP312.iB,ARK.SSP312.eB-ARK.SSP312.eD,ARK.SSP312.iB-ARK.SSP312.iD);
        accepted := if valid then h else 0;
        suggested := h;
      else
        (endpoint,accepted,suggested) := ARK.SSP312.step(function slow(),t,x,h,fill(tolerance,2),
          tolerance,implicitRhs=function stiff(),linearize=function jacobian());
      end if;
    elseif method == 4 then
      if fixed > 0 then
        (endpoint,error,valid) := DE.AdditiveRungeKutta.trial(
          function slow(),function stiff(),t,x,h,jacobian(t,x),fill(tolerance,2),
          ARK.SSPLSPUM.eA,ARK.SSPLSPUM.iA,ARK.SSPLSPUM.eC,ARK.SSPLSPUM.iC,
          ARK.SSPLSPUM.eB,ARK.SSPLSPUM.iB,ARK.SSPLSPUM.eB-ARK.SSPLSPUM.eD,ARK.SSPLSPUM.iB-ARK.SSPLSPUM.iD);
        accepted := if valid then h else 0;
        suggested := h;
      else
        (endpoint,accepted,suggested) := ARK.SSPLSPUM.step(function slow(),t,x,h,fill(tolerance,2),
          tolerance,implicitRhs=function stiff(),linearize=function jacobian());
      end if;
    elseif method == 5 then
      if fixed > 0 then
        (endpoint,error,valid) := DE.AdditiveRungeKutta.trial(
          function slow(),function stiff(),t,x,h,jacobian(t,x),fill(tolerance,2),
          ARK.ARK324.eA,ARK.ARK324.iA,ARK.ARK324.eC,ARK.ARK324.iC,
          ARK.ARK324.eB,ARK.ARK324.iB,ARK.ARK324.eB-ARK.ARK324.eD,ARK.ARK324.iB-ARK.ARK324.iD);
        accepted := if valid then h else 0;
        suggested := h;
      else
        (endpoint,accepted,suggested) := ARK.ARK324.step(function slow(),t,x,h,fill(tolerance,2),
          tolerance,implicitRhs=function stiff(),linearize=function jacobian());
      end if;
    elseif method == 6 then
      if fixed > 0 then
        (endpoint,error,valid) := DE.AdditiveRungeKutta.trial(
          function slow(),function stiff(),t,x,h,jacobian(t,x),fill(tolerance,2),
          ARK.SSP423.eA,ARK.SSP423.iA,ARK.SSP423.eC,ARK.SSP423.iC,
          ARK.SSP423.eB,ARK.SSP423.iB,ARK.SSP423.eB-ARK.SSP423.eD,ARK.SSP423.iB-ARK.SSP423.iD);
        accepted := if valid then h else 0;
        suggested := h;
      else
        (endpoint,accepted,suggested) := ARK.SSP423.step(function slow(),t,x,h,fill(tolerance,2),
          tolerance,implicitRhs=function stiff(),linearize=function jacobian());
      end if;
    elseif method == 7 then
      if fixed > 0 then
        (endpoint,error,valid) := DE.AdditiveRungeKutta.trial(
          function slow(),function stiff(),t,x,h,jacobian(t,x),fill(tolerance,2),
          ARK.ARK436.eA,ARK.ARK436.iA,ARK.ARK436.eC,ARK.ARK436.iC,
          ARK.ARK436.eB,ARK.ARK436.iB,ARK.ARK436.eB-ARK.ARK436.eD,ARK.ARK436.iB-ARK.ARK436.iD);
        accepted := if valid then h else 0;
        suggested := h;
      else
        (endpoint,accepted,suggested) := ARK.ARK436.step(function slow(),t,x,h,fill(tolerance,2),
          tolerance,implicitRhs=function stiff(),linearize=function jacobian());
      end if;
    elseif method == 8 then
      if fixed > 0 then
        (endpoint,error,valid) := DE.AdditiveRungeKutta.trial(
          function slow(),function stiff(),t,x,h,jacobian(t,x),fill(tolerance,2),
          ARK.ARK437.eA,ARK.ARK437.iA,ARK.ARK437.eC,ARK.ARK437.iC,
          ARK.ARK437.eB,ARK.ARK437.iB,ARK.ARK437.eB-ARK.ARK437.eD,ARK.ARK437.iB-ARK.ARK437.iD);
        accepted := if valid then h else 0;
        suggested := h;
      else
        (endpoint,accepted,suggested) := ARK.ARK437.step(function slow(),t,x,h,fill(tolerance,2),
          tolerance,implicitRhs=function stiff(),linearize=function jacobian());
      end if;
    elseif method == 9 then
      if fixed > 0 then
        (endpoint,error,valid) := DE.AdditiveRungeKutta.trial(
          function slow(),function stiff(),t,x,h,jacobian(t,x),fill(tolerance,2),
          ARK.ARK548.eA,ARK.ARK548.iA,ARK.ARK548.eC,ARK.ARK548.iC,
          ARK.ARK548.eB,ARK.ARK548.iB,ARK.ARK548.eB-ARK.ARK548.eD,ARK.ARK548.iB-ARK.ARK548.iD);
        accepted := if valid then h else 0;
        suggested := h;
      else
        (endpoint,accepted,suggested) := ARK.ARK548.step(function slow(),t,x,h,fill(tolerance,2),
          tolerance,implicitRhs=function stiff(),linearize=function jacobian());
      end if;
    elseif method == 10 then
      if fixed > 0 then
        (endpoint,error,valid) := DE.AdditiveRungeKutta.trial(
          function slow(),function stiff(),t,x,h,jacobian(t,x),fill(tolerance,2),
          ARK.ARK548b.eA,ARK.ARK548b.iA,ARK.ARK548b.eC,ARK.ARK548b.iC,
          ARK.ARK548b.eB,ARK.ARK548b.iB,ARK.ARK548b.eB-ARK.ARK548b.eD,ARK.ARK548b.iB-ARK.ARK548b.iD);
        accepted := if valid then h else 0;
        suggested := h;
      else
        (endpoint,accepted,suggested) := ARK.ARK548b.step(function slow(),t,x,h,fill(tolerance,2),
          tolerance,implicitRhs=function stiff(),linearize=function jacobian());
      end if;
    else
      endpoint := x;
      accepted := 0;
      suggested := h;
    end if;
    result := {endpoint[1],endpoint[2],accepted,suggested,error[1],error[2]};
  end compareStep;

  model Fixture "Compiled native callable step"
    input Real method, t0, h, tolerance, x[2], fixed;
    output Real result[6] = compareStep(method,t0,h,tolerance,x,fixed);
  end Fixture;
end ARKUpstreamBench;
