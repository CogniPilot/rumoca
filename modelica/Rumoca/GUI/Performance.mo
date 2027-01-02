// SPDX-License-Identifier: Apache-2.0
within Rumoca.GUI;
package Performance "Timeline projections for committed presentations and measured worker jobs"
  model TimingWindow "Live shows the latest task, worst mode searches the selected window"
    input Real barsMs,holdMs,initialMs;
    output Real live,spanMs,peakMs,spanSeconds,peakSeconds;
  equation
    live = noEvent(if barsMs > 0 then 0 else 1);
    peakMs = live*holdMs;
    spanMs = noEvent(if barsMs > 0 then barsMs elseif holdMs > 0 then holdMs else initialMs);
    spanSeconds = spanMs/1000;
    peakSeconds = peakMs/1000;
  end TimingWindow;

  model TimingCursor "A live lane can keep its last job after it ages out of the statistics"
    input Real nowMs,startMs,endMs,spanMs,live;
    output Real ageMs,active,complete,expired,recent,latest;
  equation
    ageMs = nowMs-endMs;
    active = noEvent(if startMs <= nowMs and ageMs < 0 then 1 else 0);
    complete = noEvent(if ageMs >= 0 then 1 else 0);
    expired = noEvent(if ageMs > spanMs then 1 else 0);
    recent = complete*(1-expired);
    latest = live*complete;
  end TimingCursor;

  model TimingWork "Periodic simulation tasks scale with speed. On-demand jobs have no deadline"
    input Real elapsedMs,nominalMs,simulationRate,wallClock;
    output Real budgetMs,measured,ratio,overMs,late,atLimit;
  equation
    budgetMs = noEvent(if wallClock > 0 then nominalMs elseif simulationRate > 0 then nominalMs/simulationRate else 0);
    measured = noEvent(if budgetMs > 0 then 1 else 0);
    ratio = noEvent(if budgetMs > 0 then elapsedMs/budgetMs else 0);
    overMs = measured*max(0,elapsedMs-budgetMs);
    late = noEvent(if overMs > 0 then 1 else 0);
    atLimit = noEvent(if ratio >= 1 then 1 else 0);
  end TimingWork;

  model TimingLedger "An active task can set the peak but only completed tasks contribute to deadline statistics"
    input Real priorSamples,priorLate,priorWorstMs,priorPeak;
    input Real measured,missed,overMs,ratio,complete;
    input Real ageMs,holdMs;
    output Real samples,late,worstMsOver,peakRatio;
  equation
    samples = priorSamples + complete*measured;
    late = priorLate + complete*missed;
    worstMsOver = max(priorWorstMs, complete*overMs);
    peakRatio = noEvent(if holdMs>0 and ageMs>=0 and ageMs<=holdMs then max(priorPeak,ratio) else priorPeak);
  end TimingLedger;

  model TimingAdvance "A newer state counts once even if the solver advanced multiple times between presentations"
    input Real currentSeconds,previousSeconds,gapMs,previousDrawMs;
    output Real fresh,advancedSeconds,afterDrawMs;
  equation
    advancedSeconds = max(0,currentSeconds-previousSeconds);
    fresh = noEvent(if advancedSeconds>0 then 1 else 0);
    afterDrawMs = max(0,gapMs-previousDrawMs);
  end TimingAdvance;

  model TimingCadence "Fold presentations oldest first. The first gap counts for FPS but its state precedes the measurement"
    input Real priorFrames,priorGapMs,priorStates,firstMs,firstSeconds,endMs,endSeconds,gapMs,fresh;
    output Real frameCount,gapTotalMs,stateCount,spanMs,advanceSeconds;
  equation
    frameCount = priorFrames+1;
    gapTotalMs = priorGapMs+gapMs;
    stateCount = priorStates+noEvent(if priorFrames > 0 then fresh else 0);
    spanMs = endMs-firstMs;
    advanceSeconds = endSeconds-firstSeconds;
  end TimingCadence;

  model TimingRefresh "Continue sampling the network while the panel is frozen, without replacing pinned bars"
    input Real nowMs,paintDueMs,sampleDueMs,refreshMs,sampleMs,visible,frozen,live;
    output Real sample,paint,nextPaintMs,nextSampleMs,paintBars,liveBars;
  equation
    sample = noEvent(if nowMs >= sampleDueMs then visible else 0);
    paint = noEvent(if nowMs >= paintDueMs then visible*(1-frozen) else 0);
    nextPaintMs = noEvent(if paint > 0 then nowMs+refreshMs else paintDueMs);
    nextSampleMs = noEvent(if sample > 0 then nowMs+sampleMs else sampleDueMs);
    liveBars = visible*(1-frozen)*live;
    paintBars = visible-liveBars;
  end TimingRefresh;

  model TimingStatus "Summary readouts for live, frozen and paused measurements"
    input Real targetMs,gapTotalMs,ready,running,online,expired,frozen,nowMs;
    input Real pendingSinceMs "Negative if there is no outstanding solver batch";
    output Real targetHz,hasFrames,showRate,measuring,expiredSteps,delayMs;
  equation
    targetHz = noEvent(if targetMs>0 then floor(1000/targetMs+0.5) else 0);
    hasFrames = noEvent(if gapTotalMs>0 then 1 else 0);
    showRate = running*ready;
    measuring = running*(1-ready);
    expiredSteps = online*expired;
    delayMs = noEvent(if frozen<=0 and pendingSinceMs>=0 then max(0,nowMs-pendingSinceMs) else -1);
  end TimingStatus;

  model TimingChoice "Scan newest first. Prefer timed work, rank frames by interval and jobs by relative cost"
    input Real intervalMs "Negative for a worker job";
    input Real elapsedMs,measured,ratio,previousMeasured,previousScore;
    output Real score,choose;
  equation
    score = noEvent(if intervalMs >= 0 then intervalMs elseif measured > 0 then ratio else elapsedMs);
    choose = noEvent(if measured > previousMeasured or
      (abs(measured-previousMeasured) <= 0 and score > previousScore) then 1 else 0);
  end TimingChoice;

  model TimingSegment "Idle space fills unused budget. Overruns show the complete phase breakdown"
    input Real elapsedMs,budgetMs,phaseMs;
    output Real fraction,percent;
  protected
    Real scale;
  equation
    scale = max(elapsedMs,budgetMs);
    fraction = noEvent(if scale > 0 then phaseMs/scale else 0);
    percent = 100*fraction;
  end TimingSegment;

  model TimingPeak "Keep the actual peak for the readout and the visible marker inside the bar"
    input Real ratio,limitPercent;
    output Real percent,marker,visible,atLimit;
  equation
    percent = 100*ratio;
    marker = min(limitPercent,max(0,percent));
    visible = noEvent(if ratio > 0 then 1 else 0);
    atLimit = noEvent(if ratio >= 1 then 1 else 0);
  end TimingPeak;

  model TimingRates "Presentation gaps include the first interval. State advances use their own time span"
    input Real frameCount,gapTotalMs,stateCount,spanMs,advanceSeconds,online;
    output Real fps,updates,pace,ready;
  protected
    Real scale;
  equation
    fps = noEvent(if gapTotalMs > 0 then 1000*frameCount/gapTotalMs else 0);
    ready = noEvent(if spanMs > 0 and advanceSeconds >= 0 then 1 else 0);
    scale = noEvent(if spanMs > 0 then 1000/spanMs else 0);
    updates = stateCount*scale;
    pace = noEvent(if online > 0 then min(1,advanceSeconds*scale) else advanceSeconds*scale);
  end TimingRates;

  model TimingPanel "Move by pointer or keyboard within the visible viewport"
    input Real viewWidth,viewHeight,width,height,left,top,stepX,stepY;
    input Real docked "For a lower-right dock, left and top measure the drag from the resting position";
    output Real x,y;
  protected
    Real x0,y0,margin;
  equation
    x0 = noEvent(if docked > 0 then (if viewWidth < 980 then 12 else 16)-left else left);
    y0 = noEvent(if docked > 0 then (if viewWidth < 980 then 76 else 16)-top else top);
    margin = noEvent(if docked > 0 then 10 else 0);
    x = max(0,min(x0+16*stepX,viewWidth-width-margin));
    y = max(0,min(y0+16*stepY,viewHeight-height-margin));
  end TimingPanel;

  model TimingPhases "Reattribute nested measurements without counting the parent work twice"
    input Real setupMs,graphicsMs,wavesMs,fieldMs,physicsMs,networkMs,elapsedMs,recordedMs;
    output Real setup,graphics,waves,solve,io,other;
  protected
    Real field;
  equation
    field = min(setupMs,max(0,fieldMs));
    solve = min(setupMs-field,max(0,physicsMs));
    setup = setupMs-field-solve;
    waves = wavesMs+field;
    io = min(graphicsMs,max(0,networkMs));
    graphics = graphicsMs-io;
    other = max(0,elapsedMs-recordedMs);
  end TimingPhases;

  model TimingJob "Show the in-progress part of a worker job as other work, with deadline counts only for timed jobs"
    input Real startMs,endMs,nowMs,running,recordedMs,otherMs,budgetMs,measured,missed,peakRatio;
    output Real elapsedMs,other,showCounts,hasMisses,peak;
  equation
    elapsedMs = noEvent(if running > 0 then nowMs else endMs)-startMs;
    other = otherMs+max(0,elapsedMs-recordedMs);
    showCounts = noEvent(if measured > 0 or budgetMs > 0 then 1 else 0);
    hasMisses = noEvent(if missed > 0 then 1 else 0);
    peak = noEvent(if budgetMs > 0 then peakRatio else 0);
  end TimingJob;

  model TimingBatch "Simulation duration of a worker batch. A separately clocked wave solver reports its own span"
    input Real count,stepMs,seconds,waveSpanMs "Negative durations denote absent measurements";
    output Real steps,simulatedMs,waveMs;
  equation
    steps = noEvent(if seconds >= 0 then floor(1000*seconds/stepMs+0.5) else count);
    simulatedMs = steps*stepMs;
    waveMs = noEvent(if waveSpanMs >= 0 then waveSpanMs else simulatedMs);
  end TimingBatch;

  model TimingScene "A job and its nested scene costs may overlap, so keep the largest observed duration"
    input Real wallMs,buildMs,sceneMs,wildlifeDrawMs;
    output Real costMs;
  equation
    costMs = max(max(wallMs,buildMs),max(sceneMs,wildlifeDrawMs));
  end TimingScene;

  model TimingScale "Reference frame budget and minimum duration for the detailed stage list"
    input Real targetHz,stageFloorUs;
    output Real targetMs,stageFloorMs;
  equation
    targetMs = 1000/targetHz;
    stageFloorMs = stageFloorUs/1000;
  end TimingScale;

  model TimingCost "Cost of service per target frame over the simulated span"
    input Real durationMs,spanMs,targetMs;
    output Real perFrameMs,valid;
  equation
    valid = noEvent(if spanMs > 0 then 1 else 0);
    perFrameMs = noEvent(if spanMs > 0 then durationMs/spanMs*targetMs else 0);
  end TimingCost;
  annotation(Documentation(info="<html>
<p>Read presentation gaps separately from changes of displayed state. A redraw can repeat a
state. A running job can affect the peak before it finishes, while deadline statistics use
completed jobs. See <a href=\"modelica://Rumoca.GUI.FrameRate\">FrameRate</a> for the interval
counters.</p>
</html>"));
end Performance;
