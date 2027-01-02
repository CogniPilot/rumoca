// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package DifferenceGrid "Uniform backward differences for variable-order BDF and NDF"
  import B = Rumoca.DifferentialEquations.BackwardDifferences;

  function weights "Newton basis values and step-scaled derivatives at the same coordinate"
    input Integer order(min=1,max=5);
    input Real theta "Measured in steps from the right endpoint";
    output Real w[2,5];
  protected
    Real term[2];
  algorithm
    term := {1.0,0.0};
    w := fill(0.0,2,5);
    for j in 1:order loop
      term := B.basis(theta,j,term);
      w[1,j] := term[1];
      w[2,j] := term[2];
    end for;
  end weights;

  function regrid "Difference the old basis at nodes of the new grid"
    input Integer order(min=1,max=5);
    input Real step;
    input Real previous;
    output Real transform[5,5];
  protected
    Real ratio;
    Real w[2,5];
    Integer row;
  algorithm
    ratio := step/previous;
    transform := fill(0.0,5,5);
    for j in 1:order loop
      w := weights(order,-j*ratio);
      for k in 1:order loop
        transform[j,k] := w[1,k];
      end for;
    end for;
    for degree in 1:order loop
      for offset in 0:order-degree loop
        row := order-offset;
        for k in 1:order loop
          if row == 1 then
            transform[row,k] := 0.0-transform[row,k];
          else
            transform[row,k] := transform[row-1,k]-transform[row,k];
          end if;
        end for;
      end for;
    end for;
  end regrid;

  function transformRow "Preserve the constant term and discard estimates on the old spacing"
    input Integer order(min=1,max=5);
    input Real transform[5,5];
    input Real previous[8];
    output Real row[8];
  algorithm
    row := fill(0.0,8);
    row[1] := previous[1];
    for j in 1:order loop
      for k in 1:order loop
        row[j+1] := row[j+1]+transform[j,k]*previous[k+1];
      end for;
    end for;
  end transformRow;

  function predict "Predicted state and harmonic sum at the trial point"
    input Integer order(min=1,max=5);
    input Real row[8];
    input Real harmonic[5];
    output Real sums[2];
  protected
    Integer j;
  algorithm
    sums := {0.0,0.0};
    for i in 1:order loop
      j := order+1-i;
      sums := B.predict(sums,row[j+1],harmonic[j]);
    end for;
    sums[1] := row[1]+sums[1];
  end predict;

  function interpolate "Anchor the linear term at the nearer node to reduce cancellation"
    input Integer order(min=1,max=5);
    input Real left;
    input Real row[8];
    input Real w[2,5];
    input Real fromLeft;
    output Real value;
  algorithm
    value := if fromLeft < 0.5 then left+fromLeft*row[2] else row[1]+w[1,1]*row[2];
    for j in 2:order loop
      value := value+w[1,j]*row[j+1];
    end for;
  end interpolate;

  function extend "Update one trial row and sample its state and rate at the midpoint"
    input Integer order(min=1,max=5);
    input Boolean anchored;
    input Real previous[8];
    input Real correction;
    input Real state;
    input Real w[2,5];
    output Real row[8];
    output Real midpoint;
    output Real rate;
  protected
    Integer j;
  algorithm
    row := previous;
    row[order+3] := correction-row[order+2];
    row[order+2] := correction;
    for i in 1:order loop
      j := order+2-i;
      row[j] := row[j]+row[j+1];
    end for;
    if anchored then
      row[3] := B.anchoredCurvature(row[3],correction);
    end if;
    row[1] := state;
    midpoint := interpolate(order,previous[1],row,w,0.5);
    rate := -0.0;
    for i in 1:order loop
      rate := rate+w[2,i]*row[i+1];
    end for;
  end extend;
  annotation(Documentation(info="<html>
<p>The backward differences represent successive changes on a uniform time grid. Use
<a href=\"modelica://Rumoca.DifferentialEquations.DifferenceGrid.regrid\">regrid</a>
when the step length changes. A history built at the old spacing cannot be read as
differences at the new spacing without transforming it.</p>
</html>"));
end DifferenceGrid;
