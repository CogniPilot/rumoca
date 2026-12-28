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
  function rowNorm "Length of an action gradient without squaring large entries"
    input Real gradient[:];
    output Real length;
  protected
    Real peak;
    Real squares;
  algorithm
    peak := 0;
    for j in 1:size(gradient,1) loop
      peak := max(peak,abs(gradient[j]));
    end for;
    squares := 0;
    for j in 1:size(gradient,1) loop
      squares := squares + (if peak > 0 then (gradient[j]/peak)^2 else 0);
    end for;
    length := peak*sqrt(squares);
  end rowNorm;

  function normLimit "Common scale from a reduction over positive row norms"
    input Real largest;
    input Real positiveMiddle;
    input Real factor;
    output Real limit;
  algorithm
    limit := if factor > 0 then min(largest,factor*positiveMiddle) else largest;
  end normLimit;

  function clipCotangent "Limit a row's Euclidean norm and preserve the direction and sign"
    input Real gradient[:];
    input Real length;
    input Real limit;
    output Real clipped[size(gradient,1)];
  algorithm
    clipped := if length > limit then gradient*(limit/length) else gradient;
  end clipCotangent;

  function coordinate "Direction in physical units and proposal in policy units"
    input Real gradient;
    input Real length;
    input Real limit;
    input Real actionScale;
    input Real action;
    input Real gain;
    output Real pair[2];
  protected
    Real direction;
  algorithm
    direction := if length > 0 then gradient/max(limit,length) else 0;
    pair[1] := actionScale*direction;
    pair[2] := action + gain*direction;
  end coordinate;

  function physicalRms "Displacement from a max-scaled sum of squares"
    input Real peak;
    input Real squares;
    input Integer live;
    input Integer width;
    output Real rms;
  algorithm
    rms := if live > 0 and width > 0 then peak*sqrt(squares/live/width) else 0;
  end physicalRms;

  function stepGain "Match the requested physical displacement across active coordinates"
    input Real stepRms;
    input Real rms;
    output Real gain;
  algorithm
    gain := if rms > 0 then stepRms/rms else 0;
  end stepGain;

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
    Real gain;
    Real rms;
    Real entry[2];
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
      lengths[i] := rowNorm(gradient[i,:]);
      if lengths[i] > 0 then
        liveCount := liveCount + 1;
        limit := max(limit,lengths[i]);
      end if;
    end for;
    target := action;
    if liveCount == 0 or stepRms <= 0 then
      return;
    end if;
    if clipFactor > 0 then
      limit := normLimit(limit,positiveMedian(lengths),clipFactor);
    end if;
    // Divide all clipped directions by the same limit before squaring.
    // This scale cancels in the RMS and keeps large outliers bounded.
    peak := 0;
    squares := 0;
    for i in 1:size(action,1) loop
      for j in 1:size(action,2) loop
        entry := coordinate(gradient[i,j],lengths[i],limit,actionScale[j],0,1);
        target[i,j] := entry[2];
        physical := abs(entry[1]);
        // Keep the sum of squares relative to the largest physical term.
        if physical > peak then
          squares := 1 + squares*(peak/physical)^2;
          peak := physical;
        elseif peak > 0 then
          squares := squares + (physical/peak)^2;
        end if;
      end for;
    end for;
    rms := physicalRms(peak,squares,liveCount,size(action,2));
    assert(rms > 0, "Physical action RMS is outside the representable range");
    gain := stepGain(stepRms,rms);
    for i in 1:size(action,1) loop
      for j in 1:size(action,2) loop
        target[i,j] := action[i,j] + gain*target[i,j];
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
