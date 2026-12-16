// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Warp;
package Reduction "Ordered arithmetic for one NVIDIA warp"
  constant Integer lanes = 32 "Number of lanes in one NVIDIA warp";

  function sumFullLanes "Sum each column in descending offset order"
    input Real values[lanes, :];
    output Real total[size(values, 2)];
  protected
    Real half[16, size(values, 2)];
    Real quarter[8, size(values, 2)];
    Real eighth[4, size(values, 2)];
    Real sixteenth[2, size(values, 2)];
  algorithm
    half := values[1:16, :] + values[17:32, :];
    quarter := half[1:8, :] + half[9:16, :];
    eighth := quarter[1:4, :] + quarter[5:8, :];
    sixteenth := eighth[1:2, :] + eighth[3:4, :];
    total := sixteenth[1, :] + sixteenth[2, :];
  end sumFullLanes;

  function sumLanes "Sum each column with offsets 16, 8, 4, 2 and 1"
    input Real values[lanes, :];
    input Integer activeLanes = lanes "Number of participating lanes, starting at lane one";
    output Real total[size(values, 2)];
  protected
    Real work[lanes, size(values, 2)];
    Integer offset;
  algorithm
    work := values;
    offset := lanes;
    for stage in 1:5 loop
      offset := div(offset, 2);
      for lane in 1:div(lanes, 2) loop
        if lane > offset then
          break;
        end if;
        if lane + offset <= activeLanes then
          for column in 1:size(values, 2) loop
            work[lane, column] := work[lane, column] + work[lane + offset, column];
          end for;
        end if;
      end for;
    end for;
    for column in 1:size(values, 2) loop
      total[column] := work[1, column];
    end for;
  end sumLanes;

  annotation(Documentation(info = "<html>
<p>Matches the reduction tree of one NVIDIA warp. The active lanes
form a nonempty prefix. Columns have distinct accumulators and the
tree order is part of each result's arithmetic.</p>
</html>"));
end Reduction;
