// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package BDFStartup "Select and validate the initial history from a measured Euler probe"
  import B = Rumoca.DifferentialEquations.BackwardDifferences;
  import C = Rumoca.DifferentialEquations.BDF;
  import E = Rumoca.DifferentialEquations.ExponentialStart;
  import T = Rumoca.LinearAlgebra.Transformations;

  function initialStep "Bound the Euler displacement before evaluating the model"
    input Real state[:];
    input Real rate[size(state,1)];
    input Real nominals[size(state,1)];
    input Real startTime;
    input Real initialWidth;
    output Real h;
  algorithm
    h := initialWidth;
    for i in 1:size(state,1) loop
      h := B.probeLimit(h,state[i],rate[i],nominals[i]);
    end for;
    h := max(h,B.stepFloor(startTime,initialWidth));
  end initialStep;

  function firstGrid "Keep the linear retry inside the probe while forecasting a quadratic start"
    input Real width;
    input Real change;
    input Real rtol;
    input Real limit;
    input Real minimum;
    output Real suggested;
    output Real safety;
    output Real spacing;
    output Real linear;
  protected
    Real grid[3];
  algorithm
    grid := B.startGrid(width,change,rtol,limit);
    suggested := grid[1];
    safety := grid[2];
    spacing := grid[3];
    linear := min(width,max(suggested,minimum));
  end firstGrid;

  function probe "Measure curvature and decide if a frozen linearization could resolve a fast transient"
    input Real state[:];
    input Real rate[size(state,1)];
    input Real first[size(state,1)];
    input Real atol[size(state,1)];
    input Real rtol;
    input Real h;
    input Real horizon;
    input Boolean refined;
    output Real change;
    output Boolean rapid;
  protected
    Real squares;
    Real margin;
  algorithm
    squares := -0.0;
    for i in 1:size(state,1) loop
      squares := squares+B.scaledSquare(B.probeChange(h,rate[i],first[i]),state[i],atol[i],rtol);
    end for;
    change := B.rootMeanSquare(squares,size(state,1));
    rapid := false;
    if not refined and change > 1 and T.finite(change) then
      margin := -0.0;
      for i in 1:size(state,1) loop
        margin := margin+E.decayMargin(first[i],rate[i],atol[i],h,horizon);
      end for;
      rapid := T.finite(margin) and margin > 0;
    end if;
  end probe;

  function jacobianNorm "Infinity norm in nominal coordinates, with one accumulator per row"
    input Real atol[:];
    input Integer rows[:];
    input Integer columns[size(rows,1)];
    input Real entries[size(rows,1)];
    output Real sums[size(atol,1)];
    output Real norm;
    output Boolean valid;
  protected
    Integer i;
  algorithm
    sums := fill(0.0,size(atol,1));
    for p in 1:size(rows,1) loop
      i := rows[p];
      sums[i] := E.rowNorm(sums[i],entries[p],atol[columns[p]],atol[i]);
    end for;
    norm := 0;
    valid := true;
    for j in 1:size(atol,1) loop
      valid := valid and T.finite(sums[j]);
      norm := max(norm,sums[j]);
    end for;
  end jacobianNorm;

  function decayGrid "Validate the linearized probe and choose a series or one shorter probe"
    input Real origin[:];
    input Real state[size(origin,1)];
    input Real first[size(origin,1)];
    input Real rate[size(origin,1)];
    input Real atol[size(origin,1)];
    input Real rtol;
    input Real tolerance;
    input Real h;
    input Real change;
    input Real norm;
    input Real initialWidth;
    input Real suggested;
    input Real minimum;
    input Integer rows[:];
    input Integer columns[size(rows,1)];
    input Real entries[size(rows,1)];
    output Real predicted[size(origin,1)];
    output Real spacing "Zero unless the probe supports exponential startup";
    output Real shorter "Zero unless the probe can be refined";
  protected
    Integer i;
    Integer j;
    Boolean agrees;
    Real trial;
  algorithm
    predicted := first;
    for p in 1:size(rows,1) loop
      i := rows[p];
      j := columns[p];
      predicted[i] := E.tangent(predicted[i],entries[p],state[j],origin[j]);
    end for;
    agrees := true;
    for k in 1:size(origin,1) loop
      agrees := agrees and E.probeError(h,rate[k],predicted[k],state[k],atol[k],rtol) <= tolerance;
    end for;
    trial := E.spacing(norm,initialWidth);
    spacing := if agrees and trial > 0 and trial >= max(suggested,minimum) then trial else 0;
    trial := B.tangentProbe(suggested,change,rtol,norm,tolerance);
    shorter := if spacing == 0 and trial > minimum and trial < h then trial else 0;
  end decayGrid;

  function quadraticGrid "Limit the first polynomial by the forecast midpoint defect and choose its growth policy"
    input Real origin[:];
    input Real first[size(origin,1)];
    input Real rate[size(origin,1)];
    input Real atol[size(origin,1)];
    input Real rtol;
    input Real tolerance;
    input Real width;
    input Real change;
    input Real norm;
    input Real suggested;
    input Real spacing;
    input Integer rows[:];
    input Integer columns[size(rows,1)];
    input Real entries[size(rows,1)];
    output Real work[size(origin,1)];
    output Real h;
    output Boolean fixedMargin;
  protected
    Integer i;
    Integer j;
    Real sample[2];
    Real totals[2];
    Boolean valid;
  algorithm
    h := B.curvatureGrid(width,change,spacing,norm);
    work := fill(0.0,size(origin,1));
    if h < spacing then
      for p in 1:size(rows,1) loop
        i := rows[p];
        j := columns[p];
        work[i] := E.tangent(work[i],entries[p],rate[j],first[j]);
      end for;
      totals := {0.0,0.0};
      valid := true;
      for k in 1:size(origin,1) loop
        sample := B.forecastDefect(h,width,work[k],origin[k],first[k],atol[k],rtol,tolerance);
        valid := valid and T.finite(sample[1]);
        totals := B.defectTotals(totals[1],totals[2],sample[1],sample[2]);
      end for;
      h := if valid and T.finite(totals[2]) then
        B.forecastGrid(h,totals[1],B.rootMeanSquare(totals[2],size(origin,1)),suggested) else 0;
    end if;
    work := fill(0.0,size(origin,1));
    for p in 1:size(rows,1) loop
      i := rows[p];
      work[i] := C.edge(work[i],entries[p],i == columns[p]);
    end for;
    fixedMargin := C.errorMargin(h,spacing,true,work);
  end quadraticGrid;

  function expansion "Bound a positive mode only when an isolated Gershgorin disc certifies it"
    input Real state[:];
    input Integer rows[:];
    input Integer columns[size(rows,1)];
    input Real entries[size(rows,1)];
    output Real edges[size(state,1)];
    output Integer coordinate "Zero when the Jacobian does not certify a growing mode";
    output Real step;
  protected
    Integer i;
    Integer j;
    Real diagonal;
    Real radius;
    Real coupling;
    Real bounds[3];
    Real other;
  algorithm
    diagonal := 0;
    coordinate := 0;
    step := 0;
    edges := fill(0.0,size(state,1));
    for p in 1:size(rows,1) loop
      if rows[p] == columns[p] and entries[p] > 0 and entries[p] >= diagonal then
        diagonal := entries[p];
        coordinate := rows[p];
      end if;
    end for;
    if coordinate > 0 then
      radius := 0;
      coupling := 0;
      for p in 1:size(rows,1) loop
        i := rows[p];
        j := columns[p];
        bounds := B.growthEntry(radius,coupling,edges[i],entries[p],i == coordinate,j == coordinate,i == j);
        radius := bounds[1];
        coupling := bounds[2];
        edges[i] := bounds[3];
      end for;
      other := 0;
      for k in 1:size(state,1) loop
        other := max(other,edges[k]);
      end for;
      step := B.growthLimit(diagonal,radius,coupling,other);
      if not (step > 0 and T.finite(step)) then
        coordinate := 0;
        step := 0;
      end if;
    end if;
  end expansion;
  annotation(Documentation(info="<html>
<p>Use these functions before a multistep history exists.
<a href=\"modelica://Rumoca.DifferentialEquations.BDFStartup.initialStep\">initialStep</a>
bounds the displacement of an Euler probe.
<a href=\"modelica://Rumoca.DifferentialEquations.BDFStartup.probe\">probe</a> uses the
resulting change to assess curvature. Treat that evaluation as a trial until the
initial grid has been selected and checked.</p>
</html>"));
end BDFStartup;
