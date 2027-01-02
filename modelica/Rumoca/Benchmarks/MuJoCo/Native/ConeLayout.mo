// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Native;
package ConeLayout "Checked row order and four-contact batches for the native solver"
  constant Integer tangent = -1 "A row belonging to a preceding elliptic contact";

  function organize "Check the widths and locate the matching native batch starts"
    input Integer widths[:] "Each cone's width at its normal row, zero elsewhere";
    input Integer activeRows, scalarPrefix;
    output Integer layout[size(widths, 1)];
    output Integer batches[size(widths, 1)] "Cone width at the first row of a four-contact force batch";
    output Integer lineBatches[size(widths, 1)] "Cone width at the first row of a four-contact search batch";
    output Integer unilateralEnd "Last row before the first elliptic cone";
  protected
    Integer width, nextRow, lastRun, runCount;
    Boolean matches;
  algorithm
    assert(scalarPrefix >= 0 and scalarPrefix <= activeRows and activeRows <= size(widths, 1),
      "Invalid native constraint prefix");
    layout := fill(0, size(widths, 1));
    batches := fill(0, size(widths, 1));
    lineBatches := fill(0, size(widths, 1));
    unilateralEnd := activeRows;
    for row in 1:size(widths, 1) loop
      if row > activeRows then
        break;
      end if;
      width := widths[row];
      if width <> 0 then
        assert(row > scalarPrefix and (width == 3 or width == 4 or width == 6)
          and width <= activeRows - row + 1, "Invalid native elliptic contact block");
        layout[row] := width;
        unilateralEnd := min(unilateralEnd, row - 1);
        for axis in 1:5 loop
          if axis >= width then
            break;
          end if;
          assert(widths[row + axis] == 0, "Overlapping native elliptic contacts");
          layout[row + axis] := tangent;
        end for;
      end if;
    end for;

    nextRow := unilateralEnd + 1;
    lastRun := -1;
    runCount := 0;
    for row in 1:size(widths, 1) loop
      if row > activeRows then
        break;
      end if;
      if row == nextRow then
        width := layout[row];
        matches := false;
        if width > 0 and 4*width <= activeRows - row + 1 then
          matches := layout[row + width] == width and layout[row + 2*width] == width
            and layout[row + 3*width] == width;
        end if;
        batches[row] := if matches then width else 0;
        nextRow := row + (if matches then 4*width else max(1, width));
        if batches[row] <> lastRun then
          runCount := runCount + 1;
          lastRun := batches[row];
        end if;
        // MuJoCo reserves its last run for a scalar tail.
        if runCount < 64 then
          lineBatches[row] := batches[row];
        end if;
      end if;
    end for;
  end organize;

  function gather "Copy a checked cone into a six-row buffer"
    input Real rows[:];
    input Integer startRow, width;
    output Real blockValues[6];
  algorithm
    blockValues := zeros(6);
    for axis in 1:6 loop
      if axis > width then
        break;
      end if;
      blockValues[axis] := rows[startRow + axis - 1];
    end for;
  end gather;
  annotation(Documentation(info="<html>
<p>Describe each elliptic contact by its width on the normal row and zeros on the
following rows.
<a href=\"modelica://Rumoca.Benchmarks.MuJoCo.Native.ConeLayout.organize\">organize</a>
checks for widths of 3, 4 or 6, overlap and the active row limit. The cone must start
after the scalar prefix.</p>
<p>For one scalar row and one three-row cone use widths <code>{0,3,0,0}</code>, four
active rows and a scalar prefix of one.</p>
</html>"));
end ConeLayout;
