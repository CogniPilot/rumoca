// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.MovingCompany;
model ReplayAudioFrame "Feed consecutive samples of one displayed lane into its contact sound model"
  input Real clockSeconds, priorSeconds, sameSpan, beginReplay, fullCarry;
  input Real x, y, priorX, priorY, rotation, boxGap, previousGap, leftGap, rightGap, leftBefore, rightBefore;
  input Real priorSpeed, priorDown, groundedBefore, leftWasUp, rightWasUp, leftPeakBefore, rightPeakBefore;
  input Real raisedBefore, firstFootBefore, whistledBefore, previousImpact, previousLift;
  output Real reset, impactTime, liftTime;
  output Real greeting, whistle, left, right, kick, land, lift, drag;
  output Real dragPitch, servo, servoPitch, leftPitch, rightPitch;
  output Real grounded, speed, down, leftUp, rightUp, leftPeak, rightPeak, raised, firstFoot, whistled;
protected
  Real dt, keep, impactStamp, liftStamp;
  ReplayAudio sound(
    fullCarry=fullCarry,beginReplay=beginReplay,clockSeconds=clockSeconds,
    elapsed=keep*dt,travel=sqrt((x-priorX)^2+(y-priorY)^2),
    armSpeed=keep*rotation/max(1e-12,dt),boxGap=boxGap,previousGap=previousGap,
    priorSpeed=keep*priorSpeed,priorDown=keep*priorDown,groundedBefore=keep*groundedBefore,
    impactAge=clockSeconds-impactStamp,liftAge=clockSeconds-liftStamp,
    leftGap=leftGap,rightGap=rightGap,leftBefore=leftBefore,rightBefore=rightBefore,
    leftWasUp=keep*leftWasUp,rightWasUp=keep*rightWasUp,
    leftPeakBefore=keep*leftPeakBefore,rightPeakBefore=keep*rightPeakBefore,
    raisedBefore=keep*raisedBefore,firstFootBefore=keep*firstFootBefore,whistledBefore=keep*whistledBefore);
equation
  dt=clockSeconds-priorSeconds;
  keep=noEvent(if sameSpan>0 and dt>0 and dt<=.18 then 1 else 0);
  reset=1-keep;
  impactStamp=noEvent(if keep>0 then previousImpact else clockSeconds-1);
  liftStamp=noEvent(if keep>0 then previousLift else clockSeconds-1);
  impactTime=noEvent(if sound.kick>0 or sound.land>0 then clockSeconds else impactStamp);
  liftTime=noEvent(if sound.lift>0 then clockSeconds else liftStamp);
  greeting=sound.greeting;
  whistle=sound.whistle;
  left=sound.left;
  right=sound.right;
  kick=sound.kick;
  land=sound.land;
  lift=sound.lift;
  drag=sound.drag;
  dragPitch=sound.dragPitch;
  servo=sound.servo;
  servoPitch=sound.servoPitch;
  leftPitch=sound.leftPitch;
  rightPitch=sound.rightPitch;
  grounded=sound.grounded;
  speed=sound.speed;
  down=sound.down;
  leftUp=sound.leftUp;
  rightUp=sound.rightUp;
  leftPeak=sound.leftPeak;
  rightPeak=sound.rightPeak;
  raised=sound.raised;
  firstFoot=sound.firstFoot;
  whistled=sound.whistled;
end ReplayAudioFrame;
