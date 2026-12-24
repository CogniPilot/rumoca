// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package NumericalDifferentiation "Quasi-constant-step BDF and NDF of orders one through five"
  constant Real harmonic[5] = {1,3/2,11/6,25/12,137/60};
  constant Real modification[5] = {-0.185,-1/9,-0.0823,-0.0415,0};

  function interpolateHistory "Evaluate the polynomial through the retained sample points"
    input Real nodes[:];
    input Real states[size(nodes,1),:];
    input Real coordinate;
    input Integer used=size(nodes,1) "Number of active samples";
    output Real value[size(states,2)];
  protected
    Real weight;
  algorithm
    value := zeros(size(states,2));
    for i in 1:size(nodes,1) loop
      if i <= used then
        weight := 1;
        for j in 1:size(nodes,1) loop
          if j <= used and i <> j then
            weight := weight*(coordinate-nodes[j])/(nodes[i]-nodes[j]);
          end if;
        end for;
        value := value + weight*states[i,:];
      end if;
    end for;
  end interpolateHistory;

  function formula "Construct the shifted residual and predictor for one trial"
    input Real nodes[:] "Recent time offsets, beginning at zero and strictly decreasing";
    input Real states[size(nodes,1),:];
    input Real rate[size(states,2)];
    input Real h(unit="s");
    input Boolean useNDF=true;
    input Integer used=size(nodes,1) "Number of active samples";
    output Real base[size(states,2)], predictor[size(states,2)];
    output Real scale, errorCoefficient;
  protected
    Integer order = max(1,used-1);
    Real kappa, alpha, binomial, signedWeight;
    Real known[size(states,2)], sampled[5,size(states,2)];
  algorithm
    assert(used >= 1 and used <= size(nodes,1) and order <= 5,
      "BDF and NDF require one through six active history samples");
    if used == 1 then
      base := states[1,:];
      predictor := states[1,:]+h*rate;
      scale := h;
      errorCoefficient := 0.5;
      return;
    end if;
    kappa := if useNDF then modification[order] else 0;
    alpha := harmonic[order]*(1-kappa);
    sampled := zeros(5,size(states,2));
    for j in 1:5 loop
      if j <= order then
        sampled[j,:] := interpolateHistory(nodes,states,(1-j)*h,used);
      end if;
    end for;
    known := zeros(size(states,2));
    for m in 1:5 loop
      if m <= order then
        binomial := -m;
        for j in 1:m loop
          signedWeight := binomial/m;
          known := known + signedWeight*sampled[j,:];
          binomial := -binomial*(m-j)/(j+1);
        end for;
      end if;
    end for;
    predictor := interpolateHistory(nodes,states,h,used);
    base := (-known-kappa*harmonic[order]*predictor)/alpha;
    scale := h/alpha;
    errorCoefficient := kappa*harmonic[order] + 1/(order+1);
  end formula;

  function nextStep "Compare projected step widths at neighboring orders"
    input Real nodes[6], past[6,:], xNext[size(past,2)], h;
    input Real atol[size(past,2)], rtol;
    input Integer degree, available;
    input Boolean useNDF;
    input Real sameOrderStep;
    output Real suggestedStep;
    output Integer suggestedOrder;
  protected
    Real nextPredictor[size(past,2)], coefficient, norm, width;
    Boolean regular;
  algorithm
    // Compare orders only after recent samples share the accepted step width.
    regular := degree > 0 and degree <= available and
      max({if i <= degree then abs(nodes[i]-nodes[i+1]-h) else 0 for i in 1:5}) <= 1e-7*h;
    suggestedStep := if regular or degree == 0 then sameOrderStep else min(h,sameOrderStep);
    suggestedOrder := max(1,degree);
    for candidate in 1:5 loop
      if regular and candidate <= available and abs(candidate-degree) == 1 then
        nextPredictor := interpolateHistory(nodes,past,h,candidate+1);
        coefficient := 1/(candidate+1) +
          (if useNDF then modification[candidate]*harmonic[candidate] else 0);
        norm := errorNorm(coefficient*(xNext-nextPredictor),past[1,:],xNext,atol,rtol);
        width := h*(if norm == 0 then 2 else min(2,max(0.2,0.9*norm^(-1.0/(candidate+1)))));
        if width > 1.15*suggestedStep then
          suggestedStep := width;
          suggestedOrder := candidate;
        end if;
      end if;
    end for;
  end nextStep;

  function step "Advance one accepted BDF or NDF step with caller-owned history"
    extends AcceptedStep;
    input RightHandSideJacobian linearize;
    input Real pastTimes[:](each unit="s") "Accepted times preceding t, newest first";
    input Real pastStates[size(pastTimes,1),size(x,1)];
    input Integer order(min=1,max=5)=1;
    input Boolean useNDF=true;
    input Integer historyCount(min=0)=size(pastTimes,1) "Number of valid samples in the history buffer";
    output Integer suggestedOrder(min=1,max=5);
  protected
    Integer available = min(5,min(historyCount,size(pastTimes,1)));
    Integer degree;
    Real past[6,size(x,1)], nodes[6];
    Real first[size(x,1)], J[size(x,1),size(x,1)], tolerance[size(x,1)];
    Real base[size(x,1)], predictor[size(x,1)], scale, coefficient, trial, norm;
    Boolean converged;
  algorithm
    xNext := x;
    acceptedStep := 0;
    suggestedStep := h;
    suggestedOrder := 1;
    dense := zeros(size(x,1),4);
    endDerivative := zeros(size(x,1));
    endDerivativeAvailable := false;
    if size(x,1) == 0 or not (t+h > t and rtol >= 0 and min(atol) > 0 and historyCount >= 0) then
      return;
    end if;
    past := zeros(6,size(x,1));
    nodes := zeros(6);
    past[1,:] := x;
    for i in 1:size(pastTimes,1) loop
      if i <= available then
        nodes[i+1] := pastTimes[i]-t;
        assert(nodes[i+1] < nodes[i],"BDF and NDF history must precede the accepted time in decreasing order");
        past[i+1,:] := pastStates[i,:];
      end if;
    end for;
    degree := min(available,max(1,min(5,order)));
    first := if reuseStartDerivative then startDerivative else f(t,x);
    J := linearize(t,x);
    tolerance := 0.01*(atol + rtol*abs(x));
    for attempt in 1:maxTrials loop
      trial := suggestedStep;
      if not (t+trial > t) then
        break;
      end if;
      if degree > 0 and (trial < -0.5*nodes[2] or trial > -2*nodes[2]) then
        degree := 0;
      end if;
      (base,predictor,scale,coefficient) := formula(
        nodes,past,first,trial,useNDF,degree+1);
      (xNext,endDerivative,converged) := implicitStage(f,t+trial,base,predictor,scale,
        identity(size(x,1))-scale*J,tolerance);
      norm := if converged then errorNorm(coefficient*(xNext-predictor),x,xNext,atol,rtol) else 1e300;
      suggestedStep := trial*(if not converged then 0.5 else if norm == 0 then 2
        else min(2,max(0.2,0.9*norm^(-1.0/(max(1,degree)+1)))));
      if norm <= 1 then
        acceptedStep := trial;
        (suggestedStep,suggestedOrder) := nextStep(nodes,past,xNext,trial,atol,rtol,degree,available,
          useNDF,suggestedStep);
        endDerivativeAvailable := true;
        dense := hermiteStep(x,xNext,first,endDerivative,trial);
        return;
      end if;
      degree := max(0,degree-1);
    end for;
    xNext := x;
    endDerivative := zeros(size(x,1));
  end step;

  annotation(Documentation(info="<html><p>Shampine and Reichelt (1997),
    <a href='https://doi.org/10.1137/S1064827594276424'>The MATLAB ODE Suite</a>, section 3.
    The caller retains accepted samples only. Clear the history when an event,
    input change or rewind invalidates the smooth portion of the solution.</p></html>"));
end NumericalDifferentiation;
