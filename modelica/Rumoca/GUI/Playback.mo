// SPDX-License-Identifier: Apache-2.0
within Rumoca.GUI;
package Playback "Sampling, presentation and motion detail of a placed simulation"

  model SessionBuild "Resolve the launcher's frame target before opening a placement"
    input Real optimized, hasEntity;
    input Real requestedHz, targetSlot "A negative slot means the rate was not offered";
    input Real defaultHz "Hardware setup target for a new or unrecognized selection";
    output Real calibrate, targetHz;
    output Real budgetMs "Zero keeps the timeline's own default frame budget";
  equation
    calibrate=optimized*hasEntity;
    targetHz=noEvent(if targetSlot>=0 then requestedHz else defaultHz);
    budgetMs=noEvent(if optimized>0 and targetSlot>=0 then 1000/targetHz else 0);
    annotation(Documentation(info="<html>
<p>Use a negative slot for an unavailable selection. A recognized positive target of 50 Hz
gives a 20 ms frame budget when optimization is enabled. A zero budget keeps the timeline
default.</p>
</html>"));
  end SessionBuild;

  model SessionTransport "A paused image stays sharp. Only live real-time frames enter a timing trial"
    input Real requested, paused, hidden, live;
    output Real rate, expose, measure;
  equation
    rate=noEvent(if paused>0 or hidden>0 then 0 else requested);
    expose=noEvent(if paused>0 then 0 else 1);
    measure=noEvent(if live>0 and abs(rate-1)<=0 then 1 else 0);
    annotation(Documentation(info="<html>
<p>A paused or hidden session returns a playback rate of zero. A live session counts toward
timing measurements only at rate 1. Pausing also disables exposure.</p>
</html>"));
  end SessionTransport;

  model SessionFrame "Commit match events immediately and blend only the visible poses"
    input Real formation, starting, terminal, elapsed(unit="s"), rate;
    output Real queueFrame, queuePose;
  protected
    Real smoothPlayback;
  equation
    smoothPlayback=noEvent(if starting<=0 and abs(rate-1)<=0 then 1 else 0);
    queueFrame=noEvent(if formation<=0 and terminal<=0 and elapsed>0 then smoothPlayback else 0);
    queuePose=noEvent(if formation>0 then smoothPlayback else 0);
  end SessionFrame;

  model PlayerSample "Charge each step its wall budget. Refresh text at 10 Hz and on reset"
    input Real stepSize(unit="s"), rate, suppliedMs(unit="ms") "Negative for a locally timed step";
    input Real nowMs(unit="ms"), dueMs(unit="ms");
    output Real budgetMs(unit="ms"), refresh, nextDetailMs(unit="ms");
  protected
    Real wallMs;
  equation
    wallMs=1000*stepSize/max(1e-12,rate);
    budgetMs=noEvent(if suppliedMs>=0 then suppliedMs elseif rate>0 then wallMs else 0);
    refresh=noEvent(if nowMs>=dueMs or stepSize<=0 then 1 else 0);
    nextDetailMs=nowMs+100;
  end PlayerSample;

  model PilotSample "Retain fractional time across updates of a sampled controller"
    input Real elapsed(unit="s"), carry(unit="s"), period(unit="s") "Zero for direct manipulation";
    output Real count, stepSize(unit="s"), remainder(unit="s");
  protected
    Real complete;
  equation
    complete=noEvent(max(0,floor((elapsed+carry+1e-10)/max(1e-12,period))));
    count=noEvent(if period>0 then complete elseif elapsed>0 then 1 else 0);
    stepSize=noEvent(if period>0 then period else elapsed);
    remainder=noEvent(if period>0 then carry+elapsed-count*period else 0);
  end PilotSample;

  model PilotLink "Bind the designated formation pilot or a matching solo controller at its start"
    input Real formation, sameEntity, hasRoster, requested, atSpawn;
    output Real attached;
  equation
    attached=noEvent(if sameEntity<=0 then 0 elseif formation>0 then hasRoster
      elseif requested>0 and atSpawn>0 then 1 else 0);
  end PilotLink;

  model PilotLaunch "Use the same controller for a traffic menu link and its live session"
    input Real controllers, requested "Zero-based catalog index, negative for an unknown request";
    output Real controller "A negative result leaves control to the pilot's own defaults";
  equation
    controller=noEvent(if controllers<=0 then -1
      elseif requested>=0 and requested<controllers then requested else 0);
  end PilotLaunch;

  model PilotAccess "Watch requires a configured observer. Entering without a view gives manual control"
    input Real observer, hasObserver, fixedCamera;
    output Real offered, automated;
  equation
    offered=noEvent(if observer>0 then hasObserver else 1);
    automated=noEvent(if observer>0 or fixedCamera>0 then offered else 0);
  end PilotAccess;

  model PolicyRecord "Check the task, format and controller mode before accepting a policy"
    constant Real revision=1 "Version of the policy checkpoint format";
    input Real sourceVersion, legacy, sameTask, bestRound, finiteScore;
    input Real modeReported, sameMode;
    output Real version, accepted, compatible;
  equation
    version=noEvent(if legacy>0 then revision else sourceVersion);
    accepted=noEvent(if abs(version-revision)<=0 and sameTask>0 and bestRound>=0
      and finiteScore>0 then 1 else 0);
    compatible=noEvent(if modeReported<=0 or sameMode>0 then 1 else 0);
  end PolicyRecord;

  model PolicyCandidate "Resolve a checkpoint from a file or a shared controller slot"
    input Real selected, named, sameTask, modeReported, matchesMode;
    input Real hasSignature, rows, columns, sourceRows, sourceColumns, vector;
    output Real priority "An explicit identity cannot be overridden by dimensions or the current selection";
    output Real matchesShape "The file has the controller's matrix dimensions";
    output Real asColumn "A vector is a matrix only for a single-feature controller";
  protected
    Real matchingRows;
  equation
    matchingRows=noEvent(if abs(rows-sourceRows)<=0 then 1 else 0);
    matchesShape=noEvent(if abs(columns-sourceColumns)<=0 then matchingRows else 0);
    asColumn=noEvent(if abs(columns-1)<=0 and vector>0 then matchingRows else 0);
    priority=noEvent(if named>0 then 4*sameTask
      elseif modeReported>0 then 3*matchesMode
      elseif (hasSignature>0 and matchesShape>0) or asColumn>0 then 2
      else selected);
  end PolicyCandidate;

  model PolicyOwner "Modes of one vehicle share storage, but only the active task can clear it"
    input Real hasMode, hasView, stored, named, sameTask;
    output Real useView, active, canClear;
  equation
    useView=hasMode*hasView;
    active=stored*noEvent(if named>0 then sameTask else 1-useView);
    canClear=noEvent(if hasMode>0 then active else 1);
  end PolicyOwner;

  model PolicyDemand "Request a learned controller only for a compatible pilot actually using it"
    input Real sameEntity, samePilot, formation, selected, inRoster;
    output Real required;
  equation
    required=noEvent(if sameEntity<=0 or samePilot<=0 then 0
      elseif formation>0 then inRoster else selected);
  end PolicyDemand;

  model ShaftExposure "Resolve at least two samples per repeated feature with hysteresis on return"
    input Real previous(unit="rad"), phase(unit="rad"), elapsed(unit="s"), repeats, wasSwept;
    output Real rpm, swept, sense;
  protected
    constant Real tau=6.283185307179586;
    Real delta, limit;
  equation
    delta=phase-previous;
    limit=noEvent(if wasSwept>0 then 0.36 else 0.5);
    rpm=60*delta/(tau*elapsed);
    swept=noEvent(if abs(delta)*repeats>tau*limit then 1 else 0);
    sense=noEvent(if abs(rpm)<0.5 then 0 elseif rpm>0 then 1 else -1);
  end ShaftExposure;
  annotation(Documentation(info="<html>
<p>Use <a href=\"modelica://Rumoca.GUI.Playback.SessionBuild\">SessionBuild</a> to choose a
frame budget and
<a href=\"modelica://Rumoca.GUI.Playback.SessionTransport\">SessionTransport</a> to determine
when playback advances. A paused or hidden view can stop presentation independently of the
requested speed.</p>
</html>"));
end Playback;
