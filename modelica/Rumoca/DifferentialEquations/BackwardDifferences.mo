// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package BackwardDifferences "Numerical differentiation in backward-difference coordinates"
  constant Real harmonic[5] = {1,3/2,11/6,25/12,137/60};
  constant Real modification[5] = {-0.185,-1/9,-0.0823,-0.0415,0};

  function proposal "Land on the bound when the remainder is below the coordinate resolution"
    input Real t;
    input Real stop;
    input Real proposed;
    output Real trial[3] "Spacing, right coordinate and represented duration";
  protected
    Real remaining;
    Real h;
    Real right;
  algorithm
    remaining := stop-t;
    if remaining-proposed <= FixedStep.roundoff(t,remaining) then
      h := remaining;
      right := stop;
    else
      h := proposed;
      right := t+proposed;
    end if;
    trial := {h,right,right-t};
  end proposal;

  function stepFloor "Keep a retry distinguishable from the last accepted coordinate"
    input Real t;
    input Real initialStep;
    output Real limit;
  algorithm
    limit := max(min(4*2.220446049250313e-16*abs(initialStep),1e-13),2*FixedStep.roundoff(t,0));
  end stepFloor;

  function startLimit "Maximum probe within the remaining host interval"
    input Real t;
    input Real stop;
    input Real initialStep;
    output Real limit;
  algorithm
    limit := min(initialStep,stop-t);
  end startLimit;

  function midpointTime "Use the step of the difference grid, including on clipped trials"
    input Real t;
    input Real h;
    output Real midpoint;
  algorithm
    midpoint := FixedStep.stageTime(t,h,t+h,0.5);
  end midpointTime;

  function growthBoundary "Do not retry for a difference below the grid resolution"
    input Real t;
    input Real limit;
    output Real boundary;
  algorithm
    boundary := limit+FixedStep.roundoff(t,limit);
  end growthBoundary;

  function retry "Spacing after a failed nonlinear solve or startup probe"
    input Real h;
    output Real reduced;
  algorithm
    reduced := 0.25*h;
  end retry;

  function probeChange "Euler probe change in state units"
    input Real h;
    input Real rate;
    input Real initialRate;
    output Real change;
  algorithm
    change := h*(rate-initialRate);
  end probeChange;

  function samplingCoordinates "Sample from the nearer endpoint of the represented interval"
    input Real left;
    input Real right;
    input Real requested;
    output Real theta[2];
  protected
    Real t;
    Real width;
  algorithm
    t := max(left,min(right,requested));
    width := right-left;
    theta := {(t-left)/width,(t-right)/width};
  end samplingCoordinates;

  function defectTotals "Maximum state error and accumulated mean-square numerator"
    input Real largest;
    input Real squares;
    input Real stateError;
    input Real excursionSquare;
    output Real totals[2];
  algorithm
    totals := {max(largest,stateError),squares+excursionSquare};
  end defectTotals;

  function growthEntry "Accumulate the isolated row, column and remaining Gershgorin discs"
    input Real rowRadius;
    input Real columnRadius;
    input Real edge;
    input Real value;
    input Boolean selectedRow;
    input Boolean selectedColumn;
    input Boolean diagonal;
    output Real bounds[3];
  algorithm
    bounds := {if selectedRow and not selectedColumn then rowRadius+abs(value) else rowRadius,
      if selectedColumn and not selectedRow then max(columnRadius,abs(value)) else columnRadius,
      if selectedRow or selectedColumn then edge else edge+(if diagonal then value else abs(value))};
  end growthEntry;

  function coefficients "Harmonic sum, implicit weight and error coefficient at order k"
    input Integer k(min=1,max=5);
    input Boolean useNDF=true;
    output Real weights[3];
  protected
    Real kappa = if useNDF then modification[k] else 0;
  algorithm
    weights := {harmonic[k],harmonic[k]*(1-kappa),1/(k+1) + kappa*harmonic[k]};
  end coefficients;

  function stepFactor "Bounded step ratio from dimensionless local error"
    input Real norm;
    input Real degree;
    input Real growth=2;
    input Real safety=1 "Additional safety multiplier for accepted grids";
    output Real factor;
  algorithm
    factor := if norm <= 0 then growth else min(growth,safety*max(0.2,0.9*norm^(-1.0/(degree+1))));
  end stepFactor;

  function growthError "Estimate sustained error on an equal-order, equal-spacing grid"
    input Real previous;
    input Real current;
    output Real estimate;
  algorithm
    // Cancellation in one correction can suggest a large step that the
    // next order+1 accepted steps will have to share. Smooth a decrease
    // over two intervals, but honor a rising estimate immediately.
    estimate := max(current,sqrt((previous*previous+current*current)/2));
  end growthError;

  function errorMarginFactor "Keep the linear grid's error margin at every order"
    input Real norm;
    input Real degree;
    input Real growth;
    input Real safety "Positive first-order spacing multiplier";
    output Real factor;
  algorithm
    // A spacing multiplier s budgets s^(degree+1) of the local error.
    // Keep the first-order budget s^2 when increasing the order on a
    // curvature-limited grid. The acceptance test still sees the full norm.
    factor := stepFactor(norm/(safety*safety),degree,growth);
  end errorMarginFactor;

  function rejectionFactor "Reduce the trial spacing without discarding the accepted history"
    input Real norm;
    input Real degree;
    input Boolean retry;
    output Real factor;
  algorithm
    // A rate jump can make the defect decrease only linearly with h.
    // After a rejected retry, bisect at least once per trial even if
    // the high-order error predictor suggests a smaller reduction.
    factor := stepFactor(norm,degree,if retry then 0.5 else 0.9);
  end rejectionFactor;

  function orderThreshold "Minimum suggested step to switch to a neighboring order"
    input Real current;
    input Real safety=1;
    output Real threshold;
  algorithm
    // A damped proposal already reserves room for the cost of a grid change.
    threshold := if safety < 1 then current else 1.15*current;
  end orderThreshold;

  function preferOrder "Permit a tie only when increasing order on a nonconstant solution"
    input Real reference;
    input Real safety;
    input Real alternative;
    input Boolean increasing;
    input Real error;
    output Boolean preferred;
  protected
    Real threshold = orderThreshold(reference,safety);
  algorithm
    preferred := alternative > threshold or
      (increasing and error > 0 and alternative == threshold);
  end preferOrder;

  function gridStep "Choose the spacing of the next regular grid"
    input Real h;
    input Real ratio "Step ratio permitted by the error estimate";
    output Real width;
  algorithm
    // A grid change rebuilds the difference table and shifted factor.
    // Require 25% growth to pay for it, then use the error controller's
    // full bounded proposal. A ratio between one and two can be sustained
    // for many steps on a smooth solution.
    width := h*(if ratio >= 1.25 then ratio else 1);
  end gridStep;

  function supportedGrowth "Keep the backward grid inside the current smooth interval"
    input Real t;
    input Real restart;
    input Real h;
    input Real ratio;
    input Real order;
    output Real growth;
  algorithm
    // Regridding a degree k polynomial needs nodes back to t-k*growth*h.
    // During a rapid start the extrapolation beyond the restart is unreliable.
    growth := min(ratio,max(1,(t-restart)/(order*h)));
  end supportedGrowth;

  function basis "Next Newton basis polynomial and its derivative in units of h"
    input Real theta "Coordinate measured from the most recent sample in steps";
    input Real j "One-based degree";
    input Real previous[2] "Value and derivative for degree j-1";
    output Real next[2];
  protected
    Real shift = theta+(j-1);
  algorithm
    next := {shift*previous[1]/j, (previous[1]+shift*previous[2])/j};
  end basis;

  function predict "Accumulate a prediction and harmonic sum, one difference at a time"
    input Real sums[2];
    input Real difference;
    input Real harmonic;
    output Real next[2];
  algorithm
    next := {sums[1]+difference, sums[2]+harmonic*difference};
  end predict;

  function shift "Jacobian multiplier in the implicit correction system"
    input Real h;
    input Real alpha;
    output Real scale;
  algorithm
    scale := h/alpha;
  end shift;

  function residual "Negative shifted residual in correction coordinates"
    input Real h;
    input Real alpha;
    input Real harmonicSum;
    input Real correction;
    input Real rate;
    output Real rhs;
  algorithm
    rhs := (h*rate-harmonicSum)/alpha-correction;
  end residual;

  function correct "Update the accumulated correction and recover the iterate"
    input Real prediction;
    input Real correction;
    input Real increment;
    input Real damping;
    output Real iteration[2];
  protected
    Real delta = correction+damping*increment;
  algorithm
    iteration := {delta,prediction+delta};
  end correct;

  function scaledError "Error in units of the tolerance at the tested point"
    input Real error;
    input Real value;
    input Real atol;
    input Real rtol;
    output Real scaled;
  algorithm
    scaled := error/(atol+rtol*abs(value));
  end scaledError;

  function scaledSquare "Contribution to a weighted sum of squares"
    input Real error;
    input Real value;
    input Real atol;
    input Real rtol;
    output Real square;
  protected
    Real scaled = scaledError(error,value,atol,rtol);
  algorithm
    square := scaled*scaled;
  end scaledSquare;

  function secantWeight "Fix one scalar product for the entire chord solve"
    input Real prediction;
    input Real atol;
    input Real rtol;
    output Real weight;
  algorithm
    weight := 1/(atol + rtol*abs(prediction));
  end secantWeight;

  function innerProductTerm "Contribution to the weighted inner product"
    input Real weight;
    input Real x;
    input Real y;
    output Real term;
  algorithm
    term := (weight*x)*(weight*y);
  end innerProductTerm;

  function secantPair "Change in preconditioned residual and the corresponding displacement"
    input Real fromPoint[2] "Correction and accumulated displacement";
    input Real toPoint[2];
    output Real pair[2];
  algorithm
    pair := {fromPoint[1]-toPoint[1],toPoint[2]-fromPoint[2]};
  end secantPair;

  function orthogonalize "Apply one Gram-Schmidt update to both sides of a secant"
    input Real pair[2];
    input Real basisPair[2];
    input Real projection;
    output Real next[2];
  algorithm
    next := {pair[1]-projection*basisPair[1],pair[2]-projection*basisPair[2]};
  end orthogonalize;

  function independentScale "Reject nearly dependent secants before normalization"
    input Real normSquared;
    input Real originalSquared;
    input Real epsilon;
    output Real scale;
  algorithm
    scale := if normSquared > 64*epsilon*originalSquared then 1/sqrt(normSquared) else 0;
  end independentScale;

  function normalizePair "Scale both sides by the inverse residual norm"
    input Real pair[2];
    input Real scale;
    output Real next[2];
  algorithm
    next := {scale*pair[1],scale*pair[2]};
  end normalizePair;

  function acceleratedStep "Apply one term of the inverse multisecant update"
    input Real step;
    input Real basisPair[2] "Unit residual change q and corresponding displacement u";
    input Real projection "Weighted inner product of q and the unmodified correction";
    output Real next;
  algorithm
    next := step + projection*(basisPair[2]-basisPair[1]);
  end acceleratedStep;

  function midpointDefect "Midpoint residual against the state and the excursion"
    input Real h;
    input Real polynomialRate "Polynomial derivative in units of h";
    input Real rate;
    input Real value;
    input Real origin "State at the last history restart";
    input Real atol;
    input Real rtol;
    input Real correctionBudget "Newton correction tolerance in local error units";
    output Real defect[2] "Absolute state defect and squared excursion defect";
  algorithm
    defect := weightedDefect(polynomialRate-h*rate,h*rate,value,origin,
      abs(value-origin),atol,rtol,correctionBudget);
  end midpointDefect;

  function weightedDefect "Scale a residual in state units against the state and its excursion"
    input Real residual;
    input Real increment;
    input Real value;
    input Real origin "State at the last history restart";
    input Real displacement "Distance traveled from the restart, zero for a forecast";
    input Real atol;
    input Real rtol;
    input Real correctionBudget;
    output Real defect[2] "Absolute state defect and squared excursion defect";
  protected
    // A first-order step resolving a smooth mode advances by about
    // sqrt(rtol) of its amplitude. Use that rate scale during startup
    // and the observed excursion when approaching a turning point.
    Real rateScale = abs(increment)/sqrt(rtol);
    Real excursion = max(displacement,rateScale);
    // Do not ask the dense extension to resolve below the accuracy
    // of its endpoint solve. The ordinary state check still applies.
    Real magnitude = min(abs(value),max(excursion,correctionBudget*abs(value)));
    // Near a nominal operating point the absolute allowance can hide
    // the entire motion. Also test in coordinates relative to the start,
    // translating the nearer signed nominal by the same offset.
    Real nominalDistance = abs(atol-rtol*abs(origin));
    // Split the gap to Newton accuracy equally on a log scale. Bound
    // the refinement by this fraction and restore the full allowance
    // once the displacement reaches this fraction of the nominal.
    Real fraction = sqrt(correctionBudget);
    Real localWeight = max(fraction*atol,
      nominalDistance+rtol*max(displacement/fraction,rateScale));
    Real scaled = residual/min(atol+rtol*magnitude,localWeight);
  algorithm
    defect := {abs(scaledError(residual,value,atol,rtol)),scaled*scaled};
  end weightedDefect;

  function correctionUncertainty "Bounded local error, step displacement and signed error fraction"
    input Real correction "Source state correction from its predictor";
    input Real value "Solved source state";
    input Real atol;
    input Real rtol;
    input Real correctionBudget;
    input Real coefficient "Local error coefficient for the current order";
    input Real previous;
    output Real measures[3];
  protected
    Real budget = correctionBudget*(atol+rtol*abs(value));
    Real error = coefficient*correction;
    Real movement = value-previous;
  algorithm
    measures := {min(abs(error),budget), movement, if movement == 0 then 0 else error/movement};
  end correctionUncertainty;

  function coupledRate "Accumulate one off-diagonal contribution to the rate uncertainty"
    input Real accumulated;
    input Real derivative "Partial derivative of the target rate with respect to the source state";
    input Real uncertainty;
    input Real correction "Source state correction from its predictor";
    input Real coefficient;
    input Real movement "Source state displacement";
    input Real fraction "Target state error as a fraction of its displacement";
    output Real rate;
  protected
    Real relativeError = coefficient*correction - fraction*movement;
  algorithm
    // A shared shift along the step moves both states together and is
    // already tested by the endpoint estimate. Only the part that
    // changes their relative motion can excite a stiff difference.
    rate := accumulated+abs(derivative)*min(uncertainty,abs(relativeError));
  end coupledRate;

  function coupledSquare "Estimate the effect of neighbouring corrections on one state"
    input Real rate;
    input Real h;
    input Real previous;
    input Real value;
    input Real midpointRate;
    input Real atol;
    input Real rtol;
    input Real coefficient "Local error coefficient for the current order";
    output Real square;
  protected
    Real movement = abs(value-previous);
    // Compare the transfer with the error represented by a correction
    // as large as the step itself, including at a turning point.
    Real scale = max(atol+rtol*abs(value),coefficient*max(movement,abs(h*midpointRate)));
    Real scaled = min(h*rate,movement)/scale;
  algorithm
    // This extra check measures the resolved change. It vanishes at
    // equilibrium and leaves the state and midpoint tests intact.
    square := scaled*scaled;
  end coupledSquare;

  function newtonTolerance "Residual correction budget in units of local error"
    input Real rtol;
    input Real epsilon;
    output Real tolerance;
  algorithm
    tolerance := min(0.03,max(sqrt(rtol),10*epsilon/max(rtol,epsilon)));
  end newtonTolerance;

  function probeLimit "Limit a startup prediction to one percent of a coordinate's scale"
    input Real bound "Step bound from the caller and prior coordinates";
    input Real value;
    input Real rate;
    input Real nominal "Positive state nominal supplied by the component";
    output Real limit;
  algorithm
    // An Euler trial can leave a component's domain before firstStep has
    // measured curvature. Near zero the nominal supplies the state scale.
    limit := if abs(rate) > 0 then
      min(bound, 0.01*max(abs(value),nominal)/abs(rate)) else bound;
  end probeLimit;

  function firstStep "Start from a forward Euler probe and its rate increment"
    input Real probe;
    input Real change "Weighted norm of h times the increment in the rate";
    input Real rtol;
    output Real proposal[2] "Initial spacing and growth safety multiplier";
  protected
    Real grid[3];
  algorithm
    grid := startGrid(probe,change,rtol,probe);
    proposal := {grid[1],grid[2]};
  end firstStep;

  function probeResolved "Can the Euler increment estimate local curvature?"
    input Real change;
    input Real rtol;
    output Boolean resolved;
  algorithm
    // The relative increment is change*rtol. Compare it to the geometric
    // mean of rtol and one.
    resolved := change*sqrt(rtol) < 1;
  end probeResolved;

  function tangentProbe "Reprobe inside a rapid transient before seeding the differences"
    input Real linear "Proposed first-order spacing";
    input Real change;
    input Real rtol;
    input Real jacobianNorm;
    input Real correction "Newton correction budget in local error units";
    output Real width;
  algorithm
    // An uncertainty of one correction budget can change the Euler
    // displacement by at most linear*jacobianNorm*correction error units.
    // Reprobe only if this could exhaust the step budget. The measured
    // change is O(h^2), so scaling the linear step by the correction
    // budget targets half its square in weighted error units.
    width := if not probeResolved(change,rtol) and linear*correction*jacobianNorm > 1
      then linear*correction else 0;
  end tangentProbe;

  function startGrid "Choose a first-order grid and an optional quadratic trial"
    input Real probe "Spacing of the forward Euler probe";
    input Real change "Weighted norm of probe times the rate increment";
    input Real rtol;
    input Real limit "Maximum first spacing allowed by the host";
    output Real grid[3] "Linear spacing, growth safety and optional quadratic spacing";
  protected
    Boolean resolved;
    Real budget;
    Real linear;
    Real h;
  algorithm
    // On a resolved probe, limit the accumulated error of the first-order
    // steps and damp growth while the higher differences become reliable.
    // A probe spanning a rapid transient retains the full local controller.
    resolved := probeResolved(change,rtol);
    budget := if resolved then 0.05 else 0.5;
    linear := probe*sqrt(budget/max(budget,change));
    // The first quadratic grid also lasts several steps before an order
    // change. Budget the same fraction of local error as for the linear
    // grid. For a cubic leading error h scales as (budget*rtol)^(1/3),
    // and the measured second difference scales as h^2/rtol.
    // Limit extrapolation to two ordinary fivefold grid increases.
    h := if change > 0 then
      min(limit,probe*min(25,budget^(1/3)/sqrt(rtol^(1/3)*change))) else 0;
    grid := {linear,if resolved then 0.5 else 1.0,quadraticSpacing(h,linear,resolved)};
  end startGrid;

  function quadraticSpacing "Try the higher order only if it can cover two linear steps"
    input Real h;
    input Real linear;
    input Boolean resolved=true;
    output Real trial;
  algorithm
    trial := if resolved and h >= 2*linear then h else 0;
  end quadraticSpacing;

  function curvatureGrid "Bound the quadratic trial when a Jacobian time scale fits inside it"
    input Real probe "Spacing of the Euler probe";
    input Real change "Weighted norm of probe times the rate increment";
    input Real spacing "Proposed quadratic spacing, or zero without a trial";
    input Real jacobianNorm "Scaled row-sum norm at the start";
    output Real trial;
  algorithm
    // The quadratic displacement beyond the tangent has estimated size
    // (spacing/probe)^2*change/2. When the Euler probe can amplify a fast
    // mode, allow one error unit of that displacement before checking the
    // actual endpoint and the defect of the continuous extension.
    trial := if spacing*jacobianNorm > 1 and change > 0 then
      min(spacing,probe*sqrt(2/change)) else spacing;
  end curvatureGrid;

  function forecastDefect "Estimate the effect of the quadratic displacement on the midpoint rate"
    input Real h;
    input Real probe;
    input Real product "Jacobian applied to the rate increment of the Euler probe";
    input Real origin;
    input Real initialRate;
    input Real atol;
    input Real rtol;
    input Real correctionBudget;
    output Real defect[2];
  protected
    // At h/2 the quadratic term is h^2/8 times the estimated acceleration.
    // Linearize its effect on the rate and multiply by h for state units.
    Real residual = (h/probe)*(h*h/8)*product;
  algorithm
    defect := weightedDefect(residual,h*initialRate,origin,origin,0,atol,rtol,correctionBudget);
  end forecastDefect;

  function forecastGrid "Shorten a curvature-limited trial using the estimated midpoint defect"
    input Real h;
    input Real state "Maximum normalized state defect";
    input Real excursion "RMS normalized excursion defect";
    input Real linear;
    output Real trial;
  protected
    // With the start fixed the estimate scales as h^3. The excursion
    // weight can also decrease linearly, leaving at least two powers.
    Real ratio = min((1/max(1,state))^(1/3),sqrt(1/max(1,excursion)));
  algorithm
    trial := quadraticSpacing(h*ratio,linear);
  end forecastGrid;

  function starterDifferences "Backward differences at the origin of a quadratic trial"
    input Real h "Trial spacing";
    input Real probe "Spacing at which the rate increment was measured";
    input Real rate;
    input Real probeRate;
    output Real differences[2];
  protected
    Real d2=(h/probe)*h*(probeRate-rate);
  algorithm
    // The interpolant has the supplied initial slope and constant
    // acceleration (probeRate-rate)/probe, even on a shortened grid.
    differences := {h*rate-0.5*d2,d2};
  end starterDifferences;

  function anchoredCurvature "Keep the left derivative when correcting a quadratic start"
    input Real second "Updated second difference";
    input Real correction "Implicit endpoint correction";
    output Real anchored;
  algorithm
    // At the left endpoint h*P' = D1 - D2/2. The standard update
    // added the correction to both differences. Add it once more to
    // D2 so the correction to P is proportional to (t-t0)^2.
    anchored := second+correction;
  end anchoredCurvature;

  function growthLimit "Step bound for an isolated positive Jacobian mode"
    input Real diagonal(min=0) "Largest positive diagonal entry d";
    input Real rowRadius "Sum of absolute off-diagonal entries of its row";
    input Real columnRadius "Largest absolute off-diagonal entry of its column";
    input Real otherEdge "Rightmost Gershgorin edge after deleting the row and column";
    output Real step "Zero when the mode is not isolated by this test";
  protected
    Real radius;
    Boolean isolated;
  algorithm
    // Rescale the selected coordinate so that its disc has radius d/2.
    // The other discs then extend by at most rowRadius*columnRadius/(d/2).
    // An isolated disc of a real matrix contains a single real eigenvalue.
    // With h = 0.5/d this gives h*lambda < 0.75, before the implicit pole.
    radius := 0.5*diagonal;
    isolated := rowRadius*columnRadius < radius*(radius-otherEdge);
    step := if isolated then 0.5/diagonal else 0.0;
  end growthLimit;

  function chordTailLimit "Correction for which a geometric tail equals the first step"
    input Real firstNorm;
    output Real limit;
  algorithm
    // At rate q, the remaining corrections sum to q/(1-q) first steps.
    // This bound is smaller than the first step only for q < 1/2.
    limit := 0.5*firstNorm;
  end chordTailLimit;

  function contraction "Adequate decrease of the norm in a damped chord iteration"
    input Real oldNorm;
    input Real damping;
    output Real bound;
  algorithm
    bound := (1-1e-4*damping)*oldNorm;
  end contraction;

  function backtrack "Required decrease and damping for the next trial"
    input Real oldNorm;
    input Real damping;
    output Real control[2];
  algorithm
    control := {contraction(oldNorm,damping),0.5*damping};
  end backtrack;

  function rootMeanSquare "Combine the scaled component squares"
    input Real sumSquares;
    input Real count;
    output Real norm;
  algorithm
    norm := sqrt(sumSquares/count);
  end rootMeanSquare;

  annotation (Documentation(info="<html>
<p>For equally spaced samples, let D[j] be the backward difference of
order j at the latest sample. The predicting polynomial in step units is the
sum of D[j] times the basis polynomials, starting with basis {1,0}. Its value
at one is the sum of the differences. The NDF residual uses the harmonic
weights and implicit coefficient from
<a href=\"modelica://Rumoca.DifferentialEquations.NumericalDifferentiation\">NumericalDifferentiation</a>.
Solving for the correction from that prediction avoids subtracting two
nearby states to estimate local error. The same basis evaluates both the
continuous extension and its derivative.</p>
<p>For a retained chord matrix, write c(x) for the correction evaluated
at x. A trial displacement d supplies an inverse secant from c(x)-c(x+d)
to d. Orthogonalizing both sides gives pairs (q,u) with orthonormal q in
the predictor metric. The inverse map is the identity on the orthogonal
complement and takes each q to u. It proposes a displacement only.
Convergence uses a new c at the actual trial point.</p>
</html>"));
end BackwardDifferences;
