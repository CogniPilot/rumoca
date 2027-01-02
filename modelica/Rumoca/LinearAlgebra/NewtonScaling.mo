// SPDX-License-Identifier: Apache-2.0
within Rumoca.LinearAlgebra;
package NewtonScaling "Row and variable scaling for Newton systems"
  import T = Rumoca.LinearAlgebra.Transformations;

  function effective "Positive finite scale with a unit fallback"
    input Real scale;
    output Real result;
  algorithm
    result := if scale > 0.0 and T.finite(scale) then scale else 1.0;
  end effective;

protected
  function coordinateScale "Positive finite scale at a coordinate's origin"
    input Real nominal;
    input Real value;
    output Real scale;
  algorithm
    scale := effective(nominal);
    if T.finite(value) then
      scale := max(scale,abs(value));
    end if;
  end coordinateScale;

  function effectiveTolerance "Absolute threshold for a positive finite scale"
    input Real tol;
    input Real scale;
    output Real limit;
  algorithm
    limit := abs(tol)*scale;
    limit := if T.finite(limit) then max(limit,2.2250738585072014e-308)
             else 1.7976931348623157e308;
  end effectiveTolerance;

public
  function coordinate "Include a coordinate at its nominal or current magnitude"
    input Real nominal;
    input Real value;
    input Real previous = 0.0;
    output Real largest;
  algorithm
    largest := max(previous,coordinateScale(nominal,value));
  end coordinate;

  function tolerance "Absolute threshold clipped to the positive normal range"
    input Real tol;
    input Real scale;
    output Real limit;
  algorithm
    limit := effectiveTolerance(tol,effective(scale));
  end tolerance;

  function withinLimit "Check a component against a finite absolute limit"
    input Real value;
    input Real limit;
    output Boolean accepted;
  algorithm
    accepted := abs(value) <= limit;
  end withinLimit;

  function accepts "Test a single residual or correction component"
    input Real value;
    input Real scale;
    input Real tol;
    output Boolean accepted;
  algorithm
    accepted := withinLimit(value,tolerance(tol,scale));
  end accepts;

  function acceptsCorrection "Check a displacement at the scale of its origin"
    input Real correction;
    input Real nominal;
    input Real origin;
    input Real tol;
    output Boolean accepted;
  algorithm
    accepted := withinLimit(correction,effectiveTolerance(tol,coordinateScale(nominal,origin)));
  end acceptsCorrection;

  function agreesWithOrigin "Check the actual displacement after a causal sweep"
    input Real candidate;
    input Real nominal;
    input Real origin;
    input Real tol;
    output Boolean accepted;
  algorithm
    accepted := acceptsCorrection(candidate-origin,nominal,origin,tol);
  end agreesWithOrigin;

  function aboveFloor "Detect a meaningful correction at the scaled resolution"
    input Real value;
    input Real limit;
    input Real fraction;
    output Boolean significant;
  algorithm
    significant := abs(value) > fraction*limit;
  end aboveFloor;

  function assess "Test the scaled stopping criterion and the correction floor together"
    input Real values[:];
    input Real scales[size(values,1)];
    input Real tol;
    input Real floorFraction "Fraction of each absolute tolerance required to apply a correction";
    output Boolean accepted;
    output Boolean significant "An accepted vector exceeds its floor in at least one coordinate";
  protected
    Real limit;
  algorithm
    accepted := true;
    significant := false;
    for i in 1:size(values,1) loop
      limit := tolerance(tol,scales[i]);
      if not withinLimit(values[i],limit) then
        accepted := false;
        significant := false;
        break;
      end if;
      significant := significant or aboveFloor(values[i],limit,floorFraction);
    end for;
  end assess;

  function scaledMagnitude "Magnitude of one residual component in its row's units"
    input Real residual;
    input Real scale;
    output Real value;
  algorithm
    value := T.normalize(abs(residual),effective(scale));
  end scaledMagnitude;

  function residualNorm "Infinity norm and validity of the scaled residual"
    input Real values[:];
    input Real scales[size(values,1)];
    output Real largest;
    output Boolean valid;
  protected
    Real value;
  algorithm
    largest := 0.0;
    valid := true;
    for i in 1:size(values,1) loop
      value := scaledMagnitude(values[i],scales[i]);
      if not T.finite(value) then
        valid := false;
        break;
      end if;
      largest := max(largest,value);
    end for;
  end residualNorm;

  function infinityNorm "Largest unscaled residual magnitude, refusing nonfinite components"
    input Real values[:];
    output Real largest;
    output Boolean valid;
  algorithm
    largest := 0;
    valid := true;
    for i in 1:size(values,1) loop
      if not T.finite(values[i]) then
        valid := false;
        break;
      end if;
      largest := max(largest,abs(values[i]));
    end for;
  end infinityNorm;

  function classifyEntry "Report Jacobian roundoff separately from failed derivative evaluations"
    input Real value;
    output Boolean negligible;
    output Boolean significant;
  protected
    Real cutoff = 1.0e-12;
  algorithm
    negligible := abs(value) <= cutoff;
    significant := abs(value) > cutoff;
  end classifyEntry;

  function diagnosticRank "Numerical rank of an initial Jacobian at the requested tolerance"
    input Real singularValues[:];
    input Real rows;
    input Real tolerance;
    output Real threshold;
    output Integer rank;
  protected
    Real largest = 0;
  algorithm
    for i in 1:size(singularValues,1) loop
      largest := max(largest,singularValues[i]);
    end for;
    threshold := max(tolerance,2.220446049250313e-16*largest*rows);
    rank := 0;
    for i in 1:size(singularValues,1) loop
      if T.finite(singularValues[i]) and singularValues[i] > threshold then
        rank := rank+1;
      end if;
    end for;
  end diagnosticRank;

  function condition "Scale one Jacobian entry, applying the variable scale first"
    input Real coefficient;
    input Real columnScale;
    input Real rowScale;
    output Real value;
  algorithm
    value := T.normalize(T.scaleEntry(coefficient,effective(columnScale)),effective(rowScale));
  end condition;

  function residualEntry "Solve scale*delta + residual = 0 for a nonzero scale or pivot"
    input Real residual;
    input Real scale;
    output Real rhs;
  algorithm
    rhs := T.normalize(-residual,scale);
  end residualEntry;

  function correctionEntry "Physical correction at an effective variable scale"
    input Real correction;
    input Real scale;
    output Real delta;
  algorithm
    delta := T.scaleEntry(correction,scale);
  end correctionEntry;

  function scaleResidual "Form the right-hand side of a scaled Newton system"
    input Real residual[:];
    input Real scales[size(residual,1)];
    output Real rhs[size(residual,1)];
  algorithm
    rhs := fill(0.0,size(residual,1));
    for i in 1:size(residual,1) loop
      rhs[i] := residualEntry(residual[i],effective(scales[i]));
    end for;
  end scaleResidual;

  function unscale "Map the scaled correction back to physical coordinates"
    input Real correction[:];
    input Real scales[size(correction,1)];
    output Real delta[size(correction,1)];
  algorithm
    delta := correction;
    for i in 1:size(correction,1) loop
      delta[i] := correctionEntry(delta[i],effective(scales[i]));
    end for;
  end unscale;

  function measure "Include one structural entry in the finite maxima for its row"
    input Real magnitude;
    input Real contribution;
    input Real coefficient;
    input Real scale;
    output Real largest;
    output Real weighted;
    output Boolean derived "Use a fallback scale unless the row has a positive contribution";
  protected
    Real value, scaled;
  algorithm
    value := abs(coefficient);
    scaled := T.scaleEntry(value,effective(scale));
    largest := if T.finite(value) then max(magnitude,value) else magnitude;
    weighted := if T.finite(scaled) then max(contribution,scaled) else contribution;
    derived := weighted > 0.0;
  end measure;

  function roundingError "Extend a row's rounding estimate by one coordinate"
    input Real error;
    input Real coefficient;
    input Real coordinateValue;
    output Real total;
  protected
    Real term;
  algorithm
    term := abs(coefficient*coordinateValue)*2.220446049250313e-16;
    total := if T.finite(term) then error + term else error;
  end roundingError;

  function certificationCap "Relax a coordinate cap by the attainable row accuracy"
    input Real cap;
    input Real rounding;
    input Real tol;
    input Real rowScale;
    output Real limit;
  algorithm
    // At zero tolerance a nonzero rounding error removes the cap.
    limit := cap;
    if tol == 0.0 and rounding > 0.0 then
      limit := rowScale;
    elseif tol <> 0.0 and T.finite(tol) then
      limit := max(cap,T.normalize(rounding,abs(tol)));
    end if;
  end certificationCap;

  function originAccepted "Whether increasing the variable scales can only preserve acceptance"
    input Real magnitude;
    input Real largestScale;
    input Boolean derived;
    input Real residual;
    input Real rowScale;
    input Real tol;
    output Boolean accepted;
  algorithm
    // A nonempty row on its fallback could have underflowed at the origin.
    accepted := T.finite(magnitude*largestScale) and (derived or magnitude == 0.0)
                and accepts(residual,rowScale,tol);
  end originAccepted;

  function boundFraction "Restrict the trial fraction by one coordinate"
    input Real alpha;
    input Real origin;
    input Real correction;
    input Real scale;
    input Real fraction;
    output Real reduced;
  protected
    Real magnitude = max(abs(origin),abs(scale));
    Real bound = fraction*max(magnitude,2.2250738585072014e-308);
    Real step = abs(correction);
  algorithm
    reduced := if fraction > 0 and step > bound then min(alpha,T.normalize(bound,step)) else alpha;
  end boundFraction;

  function checkedFraction "Restore a full step when the relative trust bound underflows"
    input Real alpha;
    output Real usable;
  algorithm
    usable := if T.finite(alpha) and alpha > 0 then min(alpha,1.0) else 1.0;
  end checkedFraction;

  function initialFraction "Largest step within every coordinate's relative trust bound"
    input Real origin[:];
    input Real correction[size(origin,1)];
    input Real scales[size(origin,1)];
    input Real fraction;
    output Real alpha;
  algorithm
    alpha := 1.0;
    for i in 1:size(origin,1) loop
      alpha := boundFraction(alpha,origin[i],correction[i],scales[i],fraction);
    end for;
    alpha := checkedFraction(alpha);
  end initialFraction;

  function trial "Apply one scaled correction to its original coordinate"
    input Real origin;
    input Real alpha;
    input Real correction;
    output Real candidate;
    output Boolean valid;
    output Boolean changed;
  algorithm
    candidate := T.accumulate(origin,alpha,correction);
    valid := T.finite(candidate);
    changed := candidate <> origin;
  end trial;

  function halve "Reduce a trial fraction for backtracking"
    input Real alpha;
    output Real nextAlpha;
  algorithm
    nextAlpha := 0.5*alpha;
  end halve;

  function backtrack "Retry while a smaller step can exceed a coordinate's scaled tolerance"
    input Real alpha;
    input Real correction[:];
    input Real scales[size(correction,1)];
    input Real tol;
    output Real nextAlpha;
    output Boolean retry;
  algorithm
    nextAlpha := halve(alpha);
    retry := false;
    if nextAlpha > 0.0 and nextAlpha < alpha then
      for i in 1:size(correction,1) loop
        if abs(nextAlpha*correction[i]) > tolerance(tol,scales[i]) then
          retry := true;
          break;
        end if;
      end for;
    end if;
  end backtrack;

  function assignmentLimits "Infer the row scale from an isolated assignment without another Jacobian"
    input Real nominal;
    input Real previous;
    input Real candidate;
    input Real before;
    input Real after;
    input Real tol;
    output Real rowLimit;
    output Real variableLimit;
  protected
    Real scale = coordinateScale(nominal,max(abs(previous),abs(candidate)));
    Real step = abs(previous-candidate);
    Real change = abs(before-after);
    Real derived;
  algorithm
    variableLimit := effectiveTolerance(tol,scale);
    rowLimit := variableLimit;
    if step > 0 and T.finite(step) and T.finite(change) then
      derived := change/step*scale;
      if derived > 0 and T.finite(derived) then
        rowLimit := effectiveTolerance(tol,derived);
      end if;
    end if;
  end assignmentLimits;

  function decreases "A strict residual reduction beyond the row tolerance"
    input Real before;
    input Real after;
    input Real rowLimit;
    output Boolean improved;
  algorithm
    improved := T.finite(after) and abs(after)+rowLimit < abs(before);
  end decreases;

  function assignment "An isolated equation may settle a small residual with a small displacement"
    input Real before;
    input Real after;
    input Real previous;
    input Real candidate;
    input Real rowLimit;
    input Real variableLimit;
    input Boolean isolated;
    output Boolean accepted;
    output Boolean moved;
    output Boolean settled;
  protected
    Real step = previous-candidate;
  algorithm
    moved := abs(step) > variableLimit;
    settled := T.finite(after) and withinLimit(after,rowLimit);
    accepted := decreases(before,after,rowLimit) or
      (isolated and settled and abs(after) < abs(before) and withinLimit(step,variableLimit));
  end assignment;

  function probePoint "Perturb a scalar target without leaving the finite range at large magnitudes"
    input Real current;
    output Real point;
  algorithm
    point := current+1.0;
    if point == current then
      point := current-current*2.220446049250313e-16;
    end if;
  end probePoint;

  function solveProbedRow "Take a secant step using the actual displacement of the sampled target"
    input Real current;
    input Real residual;
    input Real probe;
    input Real sampled;
    output Real candidate;
    output Boolean usable;
  protected
    Real step = probe-current;
    Real slope;
  algorithm
    usable := T.finite(step) and step <> 0;
    slope := if usable then (sampled-residual)/step else 0;
    usable := T.finite(slope) and abs(slope) > 1.0e-12;
    candidate := if usable then current+residualEntry(residual,slope) else current;
  end solveProbedRow;

  function consistentRow "Compare a tangent residual to the largest contribution in the same units"
    input Real residual;
    input Real scale;
    input Real tol;
    output Boolean accepted;
  algorithm
    accepted := T.finite(residual) and T.finite(scale) and scale >= 0 and
      (residual == 0 or (scale > 0 and abs(residual) <= tol*scale));
  end consistentRow;

  function targetCorrection "Apply a row target only with a usable pivot and a resolvable correction"
    input Real residual;
    input Real pivot;
    input Real nominal;
    input Real tol;
    output Real delta;
    output Boolean usable;
  algorithm
    usable := T.finite(pivot) and abs(pivot) > 1.0e-15;
    delta := if usable then residualEntry(residual,pivot) else 0;
    usable := usable and T.finite(delta) and abs(delta) > tolerance(tol,nominal);
  end targetCorrection;

  function progress "Accept a settled residual or a strict decrease above coordinate resolution"
    input Real before;
    input Real after;
    input Real tolerance;
    input Boolean atResolution;
    output Boolean accepted;
    output Boolean settled;
  algorithm
    settled := T.finite(after) and after <= abs(tolerance);
    accepted := settled or (T.finite(after) and not atResolution and after < before);
  end progress;

  function sufficientDecrease "Require a fractional decrease proportional to the step"
    input Real before;
    input Real after;
    input Real alpha;
    input Real fraction;
    output Boolean accepted;
  algorithm
    accepted := T.finite(before) and after <= T.eliminate(1.0,fraction,alpha)*before;
  end sufficientDecrease;
  annotation(Documentation(info="<html>
<p>Use
<a href=\"modelica://Rumoca.LinearAlgebra.NewtonScaling.residualNorm\">residualNorm</a>
to measure the largest scaled residual and check its validity. Row scales describe
residual units, while coordinate scales describe changes in the unknowns.
<a href=\"modelica://Rumoca.LinearAlgebra.NewtonScaling.effective\">effective</a> falls
back to one for a nonpositive or nonfinite scale.</p>
</html>"));
end NewtonScaling;
