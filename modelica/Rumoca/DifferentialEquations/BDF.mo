// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package BDF "Adaptive implicit integration on a uniform backward-difference history"
  import B = Rumoca.DifferentialEquations.BackwardDifferences;
  import T = Rumoca.LinearAlgebra.Transformations;

  function limits "Budgets for one step, its nonlinear solves and their line searches"
    input Integer width;
    output Integer trials;
    output Integer failures;
    output Integer iterations;
    output Integer backtracks;
    output Integer depth;
  algorithm
    trials := 24;
    failures := 10;
    iterations := 8;
    backtracks := 6;
    depth := min(width,4);
    annotation(Documentation(info="<html>
<p>The five outputs are separate budgets. A step allows 24 trials and 10 failures, a
nonlinear solve allows 8 iterations, and a line search allows 6 backtracks. The final
history depth is the smaller of the supplied width and 4. For width 3 the tuple is
(24,10,8,6,3).</p>
</html>"));
  end limits;

  function chord "Disposition of a line search trial"
    input Real current;
    input Real trial;
    input Real damping;
    input Real tolerance;
    input Boolean retained;
    output Boolean accept;
    output Boolean recordSecant;
    output Real retry;
  protected
    Real control[2];
  algorithm
    control := B.backtrack(current,damping);
    accept := trial <= tolerance or trial <= control[1];
    recordSecant := retained and trial > tolerance;
    retry := control[2];
  end chord;

  function convergence "Check a measured correction and decide whether to keep the linearization"
    input Real previous;
    input Real correction;
    input Real tolerance;
    input Boolean retained;
    input Boolean weak;
    input Integer iteration "One-based trial number";
    input Integer iterations;
    output Boolean weakChord;
    output Boolean converged;
    output Real residualLimit "Zero when no independent residual check is necessary";
    output Boolean retire;
  algorithm
    weakChord := weak or (iteration == 1 and correction >= B.chordTailLimit(previous));
    converged := correction <= tolerance;
    residualLimit := if not converged or not retained or iteration == iterations then 0
      else if iteration == 1 or weakChord then tolerance else 1;
    retire := iteration > div(iterations,2);
  end convergence;

  function retry "After a nonlinear failure, refresh an outdated chord before shortening the step"
    input Integer degree;
    input Real h;
    input Integer failures;
    input Boolean stale;
    output Integer order;
    output Real width;
  algorithm
    order := if not stale and failures > 1 then max(1,degree-1) else degree;
    width := if stale then h else B.retry(h);
  end retry;

  function rejectedGrid "Retry a failed solve or a failed accuracy test on the last accepted history"
    input Integer degree;
    input Real h;
    input Real error;
    input Boolean repeated;
    input Boolean failedSolve;
    input Integer failures;
    input Boolean stale;
    input Boolean quadratic "The rejected polynomial used the initial rate as an extra constraint";
    input Real initialWidth;
    input Boolean fixedMargin;
    output Integer order;
    output Real width;
    output Boolean retainMargin;
  algorithm
    if failedSolve then
      (order,width) := retry(degree,h,failures,stale);
    else
      order := degree;
      width := h*B.rejectionFactor(error,degree,repeated);
    end if;
    // A rejected starter leaves only its first difference available.
    if quadratic then
      order := 1;
      width := min(width,initialWidth);
    end if;
    retainMargin := quadratic and fixedMargin;
  end rejectedGrid;

  function checkGrowth "Resolve an expanding mode before an implicit pole can hide its growth"
    input Real t;
    input Real h;
    input Real proposed;
    input Real limit;
    output Boolean repeatStep;
    output Real width;
  algorithm
    repeatStep := h > B.growthBoundary(t,limit);
    width := if repeatStep then min(proposed,limit) else proposed;
  end checkGrowth;

  function edge "Right edge of one Gershgorin disc of the frozen Jacobian"
    input Real partialEdge;
    input Real value;
    input Boolean diagonal;
    output Real next;
  algorithm
    next := partialEdge + (if diagonal then value else abs(value));
  end edge;

  function errorMargin "Reserve a fixed error fraction on curvature-limited or damped grids"
    input Real h;
    input Real spacing;
    input Boolean linearized;
    input Real edges[:];
    output Boolean fixedMargin;
  protected
    Boolean nonexpanding;
    Boolean damped;
  algorithm
    nonexpanding := linearized;
    damped := false;
    for i in 1:size(edges,1) loop
      nonexpanding := nonexpanding and edges[i] <= 0;
      damped := damped or edges[i] < 0;
    end for;
    fixedMargin := h < spacing or (nonexpanding and damped);
  end errorMargin;

  function growth "Apply the starter's margin to either the error budget or the spacing"
    input Integer order;
    input Real norm;
    input Real safety;
    input Boolean fixedMargin;
    output Real ratio;
  algorithm
    ratio := if fixedMargin then B.errorMarginFactor(norm,order,5.0,safety)
      else B.stepFactor(norm,order,5.0,safety);
  end growth;

  function nextStep "Choose between neighboring polynomials on a regular accepted grid"
    input Integer degree;
    input Real h;
    input Real previous;
    input Real error;
    input Real lower;
    input Real same;
    input Real higher;
    input Real safety;
    input Boolean fixedMargin;
    input Real t;
    input Boolean restarted;
    input Real origin;
    output Integer order;
    output Real width;
  protected
    Real factor;
    Real alternative;
    Real reference;
  algorithm
    order := degree;
    factor := growth(degree,B.growthError(previous,error),safety,fixedMargin);
    // Lowering the order can only improve the truncation estimate. Compare
    // it with the current truncation error, excluding the midpoint defect.
    if degree > 1 and T.finite(lower) then
      alternative := growth(degree-1,lower,safety,fixedMargin);
      reference := growth(degree,same,safety,fixedMargin);
      if B.preferOrder(reference,safety,alternative,false,error) then
        order := degree-1;
        factor := alternative;
      end if;
    end if;
    if degree < 5 and T.finite(higher) then
      alternative := growth(degree+1,higher,safety,fixedMargin);
      if B.preferOrder(factor,safety,alternative,true,error) then
        order := degree+1;
        factor := alternative;
      end if;
    end if;
    if restarted then
      factor := B.supportedGrowth(t,origin,h,factor,order);
    end if;
    width := B.gridStep(h,factor);
  end nextStep;

  function historyNorm "Truncation estimate for a candidate order on the accepted grid"
    input Real history[8,:];
    input Real atol[size(history,2)];
    input Real rtol;
    input Integer order;
    input Real coefficient;
    output Real norm;
  protected
    Real squares;
  algorithm
    squares := -0.0;
    for i in 1:size(history,2) loop
      squares := squares+B.scaledSquare(coefficient*history[order+2,i],history[1,i],atol[i],rtol);
    end for;
    norm := B.rootMeanSquare(squares,size(history,2));
  end historyNorm;

  function acceptedGrid "Adapt only after the accepted history supports neighboring orders"
    input Real history[8,:];
    input Real atol[size(history,2)];
    input Real rtol;
    input Real coefficients[5] "Error weights of the selected differentiation formula";
    input Integer degree(min=1,max=5);
    input Integer regularSteps;
    input Real h;
    input Real previous;
    input Real error;
    input Real safety;
    input Boolean fixedMargin;
    input Real t;
    input Boolean restarted;
    input Real origin;
    input Boolean limited;
    input Real limit;
    output Integer order;
    output Real width;
    output Boolean refresh;
  protected
    Real lower;
    Real same;
    Real higher;
  algorithm
    order := degree;
    width := h;
    if regularSteps > degree then
      lower := 0;
      same := 0;
      higher := 0;
      if degree > 1 then
        lower := historyNorm(history,atol,rtol,degree-1,coefficients[degree-1]);
        same := historyNorm(history,atol,rtol,degree,coefficients[degree]);
      end if;
      if degree < size(coefficients,1) then
        higher := historyNorm(history,atol,rtol,degree+1,coefficients[degree+1]);
      end if;
      (order,width) := nextStep(degree,h,previous,error,lower,same,higher,safety,
        fixedMargin,t,restarted,origin);
    end if;
    // Reassess an expanding mode before it constrains another proposal.
    refresh := limited and width > limit;
    if refresh then
      width := limit;
    end if;
  end acceptedGrid;

  function correctionNorm "Weighted RMS of a Newton correction or local truncation estimate"
    input Real state[:];
    input Real error[size(state,1)];
    input Real atol[size(state,1)];
    input Real rtol;
    input Real coefficient;
    output Real norm;
  protected
    Real squares;
  algorithm
    squares := -0.0;
    for i in 1:size(state,1) loop
      squares := squares+B.scaledSquare(coefficient*error[i],state[i],atol[i],rtol);
    end for;
    norm := B.rootMeanSquare(squares,size(state,1));
  end correctionNorm;

  function update "Apply one damped chord correction to all coordinates"
    input Real prediction[:];
    input Real previous[size(prediction,1)];
    input Real direction[size(prediction,1)];
    input Real damping;
    output Real delta[size(prediction,1)];
    output Real state[size(prediction,1)];
  protected
    Real pair[2];
  algorithm
    delta := fill(0.0,size(prediction,1));
    state := fill(0.0,size(prediction,1));
    for i in 1:size(prediction,1) loop
      pair := B.correct(prediction[i],previous[i],direction[i],damping);
      delta[i] := pair[1];
      state[i] := pair[2];
    end for;
  end update;

  function shiftedSystem "Preserve the unpreconditioned residual alongside the linear solve input"
    input Real h;
    input Real alpha;
    input Real harmonic[:];
    input Real delta[size(harmonic,1)];
    input Real rate[size(harmonic,1)];
    output Real residual[size(harmonic,1)];
    output Real correction[size(harmonic,1)];
    output Boolean valid;
  algorithm
    residual := rate;
    correction := fill(0.0,size(harmonic,1));
    valid := true;
    for i in 1:size(harmonic,1) loop
      residual[i] := B.residual(h,alpha,harmonic[i],delta[i],residual[i]);
      correction[i] := residual[i];
      valid := valid and T.finite(residual[i]);
    end for;
  end shiftedSystem;

  function midpoint "Check each state individually and the weighted excursion as a whole"
    input Real h;
    input Real state[:];
    input Real polynomialRate[size(state,1)];
    input Real rate[size(state,1)];
    input Real origin[size(state,1)];
    input Real atol[size(state,1)];
    input Real rtol;
    input Real tolerance;
    output Real defect;
    output Boolean valid;
  protected
    Real sample[2];
    Real squares;
    Real largest;
  algorithm
    largest := 0.0;
    squares := 0.0;
    valid := true;
    for i in 1:size(state,1) loop
      sample := B.midpointDefect(h,polynomialRate[i],rate[i],state[i],origin[i],atol[i],rtol,tolerance);
      valid := valid and T.finite(sample[1]);
      largest := max(largest,sample[1]);
      squares := squares+sample[2];
    end for;
    valid := valid and T.finite(squares);
    defect := max(largest,B.rootMeanSquare(squares,size(state,1)));
  end midpoint;

  function recordSecant "Append one weighted inverse secant using modified Gram-Schmidt"
    input Real residuals[:,:] "Last column is scratch";
    input Real displacements[size(residuals,1),size(residuals,2)];
    input Real prediction[size(residuals,1)];
    input Real atol[size(residuals,1)];
    input Real rtol;
    input Real fromResidual[size(residuals,1)];
    input Real fromDelta[size(residuals,1)];
    input Real toResidual[size(residuals,1)];
    input Real toDelta[size(residuals,1)];
    output Real q[size(residuals,1),size(residuals,2)];
    output Real u[size(residuals,1),size(residuals,2)];
    output Real weights[size(residuals,1)];
    output Boolean independent;
  protected
    Integer n = size(residuals,1);
    Integer k = size(residuals,2);
    Real original;
    Real projection;
    Real squared;
    Real scale;
    Real pair[2];
    Real basis[2];
  algorithm
    q := residuals;
    u := displacements;
    weights := fill(0.0,n);
    independent := k > 0 and k <= n;
    original := -0.0;
    if independent then
      for i in 1:n loop
        weights[i] := B.secantWeight(prediction[i],atol[i],rtol);
        pair := {fromResidual[i],fromDelta[i]};
        basis := {toResidual[i],toDelta[i]};
        pair := B.secantPair(pair,basis);
        q[i,k] := pair[1];
        u[i,k] := pair[2];
        original := original+B.innerProductTerm(weights[i],q[i,k],q[i,k]);
      end for;
      for j in 1:k-1 loop
        projection := -0.0;
        for i in 1:n loop
          projection := projection+B.innerProductTerm(weights[i],q[i,j],q[i,k]);
        end for;
        for i in 1:n loop
          pair := {q[i,k],u[i,k]};
          basis := {q[i,j],u[i,j]};
          pair := B.orthogonalize(pair,basis,projection);
          q[i,k] := pair[1];
          u[i,k] := pair[2];
        end for;
      end for;
      squared := -0.0;
      for i in 1:n loop
        squared := squared+B.innerProductTerm(weights[i],q[i,k],q[i,k]);
      end for;
      scale := B.independentScale(squared,original,2.220446049250313e-16);
      independent := T.finite(scale) and scale > 0;
      if independent then
        for i in 1:n loop
          pair := {q[i,k],u[i,k]};
          pair := B.normalizePair(pair,scale);
          q[i,k] := pair[1];
          u[i,k] := pair[2];
          independent := independent and T.finite(pair[1]) and T.finite(pair[2]);
        end for;
      end if;
    end if;
  end recordSecant;

  function direction "Apply the accepted inverse secants to an untouched chord correction"
    input Real q[:,:];
    input Real u[size(q,1),size(q,2)];
    input Real weights[size(q,1)];
    input Real correction[size(q,1)];
    output Real step[size(q,1)];
  protected
    Real projection;
    Real basis[2];
  algorithm
    step := fill(0.0,size(q,1));
    for i in 1:size(q,1) loop
      step[i] := correction[i];
    end for;
    for j in 1:size(q,2) loop
      projection := -0.0;
      for i in 1:size(q,1) loop
        projection := projection+B.innerProductTerm(weights[i],correction[i],q[i,j]);
      end for;
      for i in 1:size(q,1) loop
        basis := {q[i,j],u[i,j]};
        step[i] := B.acceleratedStep(step[i],basis,projection);
      end for;
    end for;
  end direction;

  function seriesValue "Horner evaluation of an exponential startup segment and its scaled derivative"
    input Real polynomial[:];
    input Real theta;
    output Real value;
    output Real rate;
  protected
    Real pair[2];
  algorithm
    pair := {0.0,0.0};
    for i in size(polynomial,1):-1:2 loop
      pair := ExponentialStart.horner(pair,polynomial[i],theta,i-1);
    end for;
    value := ExponentialStart.accumulate(polynomial[1],theta,pair[1]);
    rate := pair[2];
  end seriesValue;

  function acceptance "Finite, normalized local errors at the endpoint, midpoint and neighboring states"
    input Real endpoint;
    input Real midpoint;
    input Real coupled;
    output Real error;
    output Boolean accepted;
  algorithm
    error := max(endpoint,max(midpoint,coupled));
    accepted := T.finite(endpoint) and T.finite(midpoint) and T.finite(coupled) and error <= 1.0;
  end acceptance;

  function coupledError "Correction transfer through the off-diagonal entries of the frozen chord"
    input Real history[8,:];
    input Real state[size(history,2)];
    input Real correction[size(history,2)];
    input Real midpointRate[size(history,2)];
    input Real atol[size(history,2)];
    input Real rtol;
    input Real budget;
    input Real h;
    input Real coefficient;
    input Integer rows[:];
    input Integer columns[size(rows,1)];
    input Real entries[size(rows,1)];
    output Real norm;
  protected
    Integer n = size(history,2);
    Integer row;
    Integer column;
    Real movement[size(history,2)];
    Real fraction[size(history,2)];
    Real uncertainty[size(history,2)];
    Real rates[size(history,2)];
    Real measures[3];
    Real squares;
  algorithm
    movement := fill(0.0,n);
    fraction := fill(0.0,n);
    uncertainty := fill(0.0,n);
    rates := fill(0.0,n);
    for i in 1:n loop
      measures := B.correctionUncertainty(correction[i],state[i],atol[i],rtol,
        budget,coefficient,history[1,i]);
      uncertainty[i] := measures[1];
      movement[i] := measures[2];
      fraction[i] := measures[3];
    end for;
    for p in 1:size(rows,1) loop
      row := rows[p];
      column := columns[p];
      if row <> column then
        rates[row] := B.coupledRate(rates[row],entries[p],uncertainty[column],
          correction[column],coefficient,movement[column],fraction[row]);
      end if;
    end for;
    squares := -0.0;
    for i in 1:n loop
      squares := squares+B.coupledSquare(rates[i],h,history[1,i],state[i],
        midpointRate[i],atol[i],rtol,coefficient);
    end for;
    norm := B.rootMeanSquare(squares,n);
  end coupledError;

  function series "Integrate the frozen linearization in powers of the normalized time"
    input Real history[8,:];
    input Real rate[size(history,2)];
    input Real h;
    input Integer rows[:];
    input Integer columns[size(rows,1)];
    input Real entries[size(rows,1)];
    output Real polynomial[37,size(history,2)];
    output Real product[size(history,2)];
  protected
    Integer n = size(history,2);
    Integer i;
  algorithm
    // At the startup radius of six the last term of exp(6) is below
    // 3e-14 at degree 36. Check the actual tail on each trial.
    polynomial := fill(0.0,37,n);
    product := fill(0.0,n);
    for j in 1:n loop
      polynomial[1,j] := history[1,j];
      polynomial[2,j] := ExponentialStart.coefficient(rate[j],h,1);
    end for;
    for k in 2:36 loop
      for j in 1:n loop
        product[j] := 0;
      end for;
      for p in 1:size(rows,1) loop
        i := rows[p];
        product[i] := ExponentialStart.accumulate(product[i],entries[p],polynomial[k,columns[p]]);
      end for;
      for j in 1:n loop
        polynomial[k+1,j] := ExponentialStart.coefficient(product[j],h,k);
      end for;
    end for;
  end series;

  function tailResolved "Check the omitted terms for every coordinate before sampling a series"
    input Real polynomial[37,:];
    input Real atol[size(polynomial,2)];
    input Real h;
    input Real norm;
    output Boolean resolved;
  protected
    Real weight;
  algorithm
    weight := ExponentialStart.tailWeight(h,norm,36);
    resolved := weight >= 0;
    for i in 1:size(polynomial,2) loop
      resolved := resolved and ExponentialStart.tailBound(polynomial[37,i],atol[i],weight) <= 1;
    end for;
  end tailResolved;

  function handoff "Check the accepted endpoint against a fresh model evaluation"
    input Real h;
    input Real derivative[:];
    input Real initialRate[size(derivative,1)];
    input Real state[size(derivative,1)];
    input Real rate[size(derivative,1)];
    input Real atol[size(derivative,1)];
    input Real rtol;
    input Real tolerance;
    input Real initialStep;
    output Real next;
    output Boolean valid;
  protected
    Real measures[4];
    Real before;
    Real after;
    Real movement;
    Boolean resolved;
  algorithm
    before := 0.0;
    after := 0.0;
    movement := 0.0;
    valid := true;
    resolved := true;
    for i in 1:size(rate,1) loop
      measures := ExponentialStart.endpoint(h,derivative[i],initialRate[i],rate[i],state[i],atol[i],rtol);
      valid := T.finite(measures[1]) and T.finite(measures[2]) and T.finite(measures[3]) and T.finite(measures[4]);
      resolved := valid and measures[1] <= tolerance;
      if not resolved then
        break;
      end if;
      before := max(before,measures[2]);
      after := max(after,measures[3]);
      movement := max(movement,measures[4]);
    end for;
    next := if resolved then ExponentialStart.handoff(h,before,after,movement,tolerance,initialStep) else -1;
  end handoff;
  annotation(Documentation(info="<html>
<p>A backward differentiation formula uses earlier states to form an implicit equation
for the next state. The history here uses a uniform grid of backward differences. When
a trial fails,
<a href=\"modelica://Rumoca.DifferentialEquations.BDF.rejectedGrid\">rejectedGrid</a>
works from the last accepted history. See
<a href=\"modelica://Rumoca.DifferentialEquations.BDFStartup\">BDFStartup</a> for the
first step.</p>
</html>"));
end BDF;
