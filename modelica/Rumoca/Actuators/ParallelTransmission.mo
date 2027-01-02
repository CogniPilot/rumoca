// SPDX-License-Identifier: Apache-2.0
// Adapted from AgiBot SONIC for A3 (Apache-2.0). Copyright (c) 2026 AgiBot Inc.
// https://github.com/AgibotTech/sonic_for_a3/tree/0311d712e3d6febbafd58dcb8b09417e4b2a3bb1
within Rumoca.Actuators;
package ParallelTransmission "Inertia of a two-motor transmission"
  import Symmetric = Rumoca.LinearAlgebra.SymmetricMatrix;

  function lowerCell "Lower index of a bounded interpolation cell"
    input Real axis[:];
    input Real coordinate;
    output Integer lower;
  protected
    Integer upper;
    Integer midpoint;
  algorithm
    lower := 1;
    upper := size(axis,1);
    while upper-lower > 1 loop
      midpoint := div(upper+lower,2);
      if coordinate <= axis[midpoint] then
        upper := midpoint;
      else
        lower := midpoint;
      end if;
    end while;
    annotation(Documentation(info="<html>
<p>Use an increasing axis with at least two points. The returned one-based index and its
successor select a cell. At an interior knot the search chooses the cell to its left. Points
beyond the grid select the first or last cell.</p>
</html>"));
  end lowerCell;

  function sampleJacobian "Interpolate a two-axis velocity map and its directional derivative"
    input Real pitchAxis[:];
    input Real rollAxis[:];
    input Real table[size(pitchAxis,1),size(rollAxis,1),2,2];
    input Real position[2];
    input Real velocity[2];
    output Real jacobian[2,2];
    output Real rate[2,2];
  protected
    Integer i;
    Integer j;
    Real dp;
    Real dr;
    Real wp;
    Real wr;
    Real vp;
    Real vr;
    Real low[2,2];
    Real high[2,2];
  algorithm
    assert(size(pitchAxis,1)>=2 and size(rollAxis,1)>=2,"Ankle transmission requires two points on each axis");
    i := lowerCell(pitchAxis,position[1]);
    j := lowerCell(rollAxis,position[2]);
    dp := pitchAxis[i+1]-pitchAxis[i];
    dr := rollAxis[j+1]-rollAxis[j];
    assert(dp>0 and dr>0,"Ankle table axes must increase over the sampled cell");
    wp := min(1,max(0,(position[1]-pitchAxis[i])/dp));
    wr := min(1,max(0,(position[2]-rollAxis[j])/dr));
    vp := if position[1] >= pitchAxis[1] and position[1] <= pitchAxis[end] then velocity[1]/dp else 0;
    vr := if position[2] >= rollAxis[1] and position[2] <= rollAxis[end] then velocity[2]/dr else 0;
    low := (1-wr)*table[i,j,:,:]+wr*table[i,j+1,:,:];
    high := (1-wr)*table[i+1,j,:,:]+wr*table[i+1,j+1,:,:];
    jacobian := (1-wp)*low+wp*high;
    rate := vp*(high-low)+vr*((1-wp)*(table[i,j+1,:,:]-table[i,j,:,:])
      +wp*(table[i+1,j+1,:,:]-table[i+1,j,:,:]));
    annotation(Documentation(info="<html>
<p>Index the table by pitch, roll, then the row and column of a 2 by 2 map. Use strictly
increasing axes with at least two points each. Bilinear interpolation clamps each coordinate
to its range and drops its contribution to the map rate strictly outside that range.</p>
</html>"));
  end sampleJacobian;

  function rotorTerms "Reflect motor inertia and velocity bias through an invertible transmission"
    input Real jacobian[2,2] "Motor-to-joint velocity map";
    input Real rate[2,2] "Time derivative of the motor-to-joint map";
    input Real motorInertia[2] "Output-shaft rotor inertias";
    input Real velocity[2] "Joint velocity";
    output Real inertia[3] "Packed upper triangle of joint-space inertia";
    output Real bias[2] "Inertia force on the left hand side of the joint equations";
  protected
    Real inverse[2,2];
    Boolean accepted;
  algorithm
    assert(min(motorInertia)>0,"Rotor inertias must be positive");
    (inverse,accepted) := Rumoca.LinearAlgebra.solve(jacobian,identity(2));
    assert(accepted,"The ankle transmission must be invertible");
    inertia := Symmetric.weightedOuterProduct(inverse[1,:],motorInertia[1])
      + Symmetric.weightedOuterProduct(inverse[2,:],motorInertia[2]);
    bias := -Symmetric.mulVec(inertia,rate*(inverse*velocity));
    annotation(Documentation(info="<html>
<p>Supply an invertible 2 by 2 map and positive rotor inertias. The result packs the upper
triangle of the joint inertia into three values and returns a separate left-hand-side bias
vector. A constant transmission has zero map rate and hence zero bias.</p>
</html>"));
  end rotorTerms;

  annotation(Documentation(info="<html>
<p>Describe a two-axis transmission with a table of motor-to-joint velocity maps. Use
<a href=\"modelica://Rumoca.Actuators.ParallelTransmission.sampleJacobian\">sampleJacobian</a>
to interpolate the map and its rate, then
<a href=\"modelica://Rumoca.Actuators.ParallelTransmission.rotorTerms\">rotorTerms</a> to
express rotor inertia in joint coordinates.</p>
</html>"));
end ParallelTransmission;
