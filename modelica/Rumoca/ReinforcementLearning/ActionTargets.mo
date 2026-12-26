// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation
within Rumoca.ReinforcementLearning;
package ActionTargets "Fixed regression targets from action gradients"
protected
  function positiveMedian "Select the middle of the nonzero row lengths"
    input Real lengths[:];
    output Real middle;
  protected
    Real heap[size(lengths,1)];
    Integer count;
    Integer last;
    Integer parent;
    Integer child;
    Integer root;
    Real swap;
  algorithm
    heap := lengths;
    count := 0;
    for i in 1:size(lengths,1) loop
      if lengths[i] > 0 then
        count := count + 1;
        heap[count] := lengths[i];
      end if;
    end for;
    // Heapify bottom up, then extract only the upper half. The root
    // holds the lower middle value and the last extraction its neighbor.
    parent := div(count,2);
    last := count;
    while parent > 0 or last > div(count+1,2) loop
      if parent > 0 then
        root := parent;
        parent := parent - 1;
      else
        swap := heap[1];
        heap[1] := heap[last];
        heap[last] := swap;
        last := last - 1;
        root := 1;
      end if;
      while 2*root <= last loop
        child := 2*root;
        if heap[min(child+1,last)] > heap[child] then
          child := child + 1;
        end if;
        if heap[root] < heap[child] then
          swap := heap[root];
          heap[root] := heap[child];
          heap[child] := swap;
          root := child;
        else
          root := last;
        end if;
      end while;
    end while;
    middle := heap[1];
    if mod(count,2) == 0 then
      middle := middle + (heap[last+1]-middle)/2;
    end if;
  end positiveMedian;

public
  function build "Clip each ascent direction and set the batch RMS in physical units"
    input Real action[:, :] "Policy output at each sampled observation";
    input Real gradient[size(action,1),size(action,2)] "Return gradient with respect to policy output";
    input Real actionScale[size(action,2)] "Physical displacement per unit of policy output";
    input Real stepRms(min=0) "Desired RMS displacement across live rows and coordinates";
    input Real clipFactor(min=0) "Multiple of the median row norm, zero disables clipping";
    output Real target[size(action,1),size(action,2)] "Fixed target in policy coordinates";
    output Integer liveCount "Number of rows with nonzero gradient";
  protected
    Real lengths[size(action,1)];
    Real peak;
    Real squares;
    Real limit;
    Real physical;
    Real rms;
  algorithm
    assert(size(action,1) > 0 and size(action,2) > 0, "Action targets require a nonempty batch and action vector");
    assert(stepRms >= 0 and clipFactor >= 0, "Step RMS and clipping factor must be nonnegative");
    for j in 1:size(action,2) loop
      assert(actionScale[j] > 0, "Each physical action scale must be positive");
    end for;
    liveCount := 0;
    lengths := zeros(size(action,1));
    limit := 0;
    for i in 1:size(action,1) loop
      peak := 0;
      for j in 1:size(action,2) loop
        peak := max(peak,abs(gradient[i,j]));
      end for;
      if peak > 0 then
        liveCount := liveCount + 1;
        squares := 0;
        for j in 1:size(action,2) loop
          squares := squares + (gradient[i,j]/peak)^2;
        end for;
        lengths[i] := peak*sqrt(squares);
        limit := max(limit,lengths[i]);
      end if;
    end for;
    target := action;
    if liveCount == 0 or stepRms <= 0 then
      return;
    end if;
    if clipFactor > 0 then
      limit := min(limit,clipFactor*positiveMedian(lengths));
    end if;
    // Divide all clipped directions by the same limit before squaring.
    // This scale cancels in the RMS and keeps large outliers bounded.
    peak := 0;
    squares := 0;
    for i in 1:size(action,1) loop
      for j in 1:size(action,2) loop
        target[i,j] := if lengths[i] > 0 then gradient[i,j]/max(limit,lengths[i]) else 0;
        physical := abs(actionScale[j]*target[i,j]);
        // Keep the sum of squares relative to the largest physical term.
        if physical > peak then
          squares := 1 + squares*(peak/physical)^2;
          peak := physical;
        elseif peak > 0 then
          squares := squares + (physical/peak)^2;
        end if;
      end for;
    end for;
    rms := peak*sqrt(squares/liveCount/size(action,2));
    assert(rms > 0, "Physical action RMS is outside the representable range");
    for i in 1:size(action,1) loop
      for j in 1:size(action,2) loop
        target[i,j] := action[i,j] + (stepRms/rms)*target[i,j];
      end for;
    end for;
  end build;

  annotation(Documentation(info="<html>
<p>Fit the policy to fixed, improved actions as in
<a href='https://proceedings.mlr.press/v139/mora21a.html'>Mora et al., PODS (2021)</a>.
Median clipping and RMS normalization follow
<a href='https://arxiv.org/abs/2611.39503'>Lu et al., NablaPO (2026)</a>,
equations 9 and 10. This implementation handles zero rows explicitly in
place of an additive numerical floor. Mask a sample with a zero gradient.</p>
<p>Clipping uses policy coordinates. The RMS uses the physical displacement
of each coordinate, actionScale times the difference between target and
action. Use unit scales for actions already in physical units.</p>
</html>"));
end ActionTargets;
