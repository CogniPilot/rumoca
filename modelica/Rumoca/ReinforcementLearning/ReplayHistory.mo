// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.ReinforcementLearning;
package ReplayHistory "Shared storage for overlapping observation histories"
  function address "Time indices for one frame of a sampled replay row"
    input Integer rows(min=1) "Number of complete steps retained by the sampler";
    input Integer frames(min=1) "Observations per history";
    input Integer slot(min=0) "Physical position of the sampled step, zero based";
    input Integer frame(min=0) "Index in the reconstructed history, zero based";
    input Integer age(min=0) "Elapsed steps since this lane last reset";
    input Boolean newestFirst;
    output Integer successor "Physical position after slot";
    output Integer source "Physical position from which to gather frame";
    output Integer lag "Steps to look back within the episode";
  protected
    Integer capacity;
  algorithm
    capacity := rows + frames - 1;
    if rows < 1 or frames < 1 or slot < 0 or slot >= capacity or
       frame < 0 or frame >= frames or age < 0 then
      successor := -1;
      source := -1;
      lag := -1;
    else
      successor := if slot + 1 == capacity then 0 else slot + 1;
      lag := min(age, if newestFirst then frame else frames - 1 - frame);
      source := if slot >= lag then slot - lag else slot + capacity - lag;
    end if;
    annotation(Documentation(info="<html>
<p>Both slot and frame start at zero. The circular storage has <code>rows + frames - 1</code>
positions. At age zero every frame reads the reset slot. Check for negative outputs before
converting a slot to a one-based Modelica subscript.</p>
</html>"));
  end address;

  annotation(Documentation(info="<html>
<p>A synchronous collector appends one frame per lane per step. The oldest retained
sample can reference another <code>frames - 1</code> steps. Keeping these extra
slots allows every sample to read the original values after wraparound. Seed
the initial window using a full history even when episode counters start at
different offsets in different lanes.</p>
<p>Use a separate logical FIFO for the sampling order. On reset a history must
be filled with repetitions of the reset frame. Clamping each lag by that lane's
episode age reproduces this padding and excludes frames from earlier episodes.
This layout requires frame values to remain unchanged after insertion. Invalid coordinates yield three negative indices.</p>
</html>"));
end ReplayHistory;
