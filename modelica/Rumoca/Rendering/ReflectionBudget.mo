// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
package ReflectionBudget "Planar water capture policy at presentation time"
  partial model Levels
    constant Real full=0, reduced=1, mirror=2, sky=3;
  end Levels;

  model Tier "Capture passes and resolution allowed at one quality level"
    extends Levels;
    input Real requested, minimum;
    output Real level, captures, compact, refraction, scale;
  equation
    level = max(minimum,requested);
    captures = noEvent(if level<sky then 1 else 0);
    compact = noEvent(if level>=reduced and level<sky then 1 else 0);
    refraction = noEvent(if level<mirror then 1 else 0);
    scale = noEvent(if compact>0 then .75 else 1);
  end Tier;

  model Preset "A dense fleet starts compact but can recover after sustained headroom"
    extends Levels;
    input Real crowded, skipCaptures, allowRefraction, current;
    output Real requested, minimum, change;
  equation
    requested = noEvent(if crowded>0 then reduced else full);
    minimum = noEvent(if skipCaptures>0 then sky elseif allowRefraction>0 then full else mirror);
    change = noEvent(if crowded>0 and current<reduced then 1 else 0);
  end Preset;

  model Frame "One presentation sample, including a possible one-second window boundary"
    extends Levels;
    input Real budgetMs, minimum, current;
    input Real initialized, priorStart, priorTime, priorTracking, priorSteady;
    input Real priorFrames, priorDraw, priorLate, priorOver;
    input Real endMs, gapMs, drawMs, missedSlots, simTime, tracking;
    output Real startMs, startTime, trackPhysics, steadyWindows;
    output Real frames, drawTotal, lateFrames, overBudgetDraws, level, reason;
  protected
    Real restart, elapsed, complete, clearWindow;
    Real count, draw, late, over, frameRate, physicsRate;
    Real missed, steady, streak, drop, recover;
  equation
    restart = noEvent(if initialized<.5 or abs(tracking-priorTracking)>.5 or simTime<priorTime then 1 else 0);
    elapsed = endMs-priorStart;
    complete = noEvent(if restart<.5 and elapsed>=1000 then 1 else 0);
    clearWindow = max(restart,complete);
    count = priorFrames+1;
    draw = priorDraw+drawMs;
    late = priorLate+noEvent(if missedSlots>0 or gapMs>=1.4*budgetMs then 1 else 0);
    over = priorOver+noEvent(if drawMs>budgetMs then 1 else 0);
    frameRate = count*budgetMs/max(1,elapsed);
    physicsRate = (simTime-priorTime)*1000/max(1,elapsed);
    missed = noEvent(if over>=3 or (late>=3 and frameRate<.94) then 1 else 0);
    steady = noEvent(if frameRate>=.95 and over<=1 and draw/count<.8*budgetMs
      and (tracking<.5 or physicsRate>=.94) then 1 else 0);
    streak = noEvent(if restart>0 then 0 elseif complete>0 then steady*(priorSteady+1) else priorSteady);
    drop = noEvent(if complete>0 and missed>0 and current<sky then 1 else 0);
    recover = noEvent(if complete>0 and streak>=4 and current>minimum then 1 else 0);
    level = current+drop-recover;
    reason = drop+2*recover;
    steadyWindows = noEvent(if reason>0 then 0 else streak);
    startMs = noEvent(if clearWindow>0 then endMs else priorStart);
    startTime = noEvent(if clearWindow>0 then simTime else priorTime);
    trackPhysics = tracking;
    frames = noEvent(if clearWindow>0 then 0 else count);
    drawTotal = noEvent(if clearWindow>0 then 0 else draw);
    lateFrames = noEvent(if clearWindow>0 then 0 else late);
    overBudgetDraws = noEvent(if clearWindow>0 then 0 else over);
  end Frame;
  annotation(Documentation(info="<html>
<p>The level codes are 0 for full, 1 for reduced, 2 for mirror and 3 for sky.
<code>Tier</code> uses the larger of the requested and minimum codes. Mirror disables
refraction and sky skips the planar capture.</p>
</html>"));
end ReflectionBudget;
