within RumPakStd.Entities.Humanoid.Microduck;
model Perception "Head-mounted VL53L5CX and microphone sound-event detector"
  parameter Real fieldOfView(unit="deg")=45;
  parameter Real rangeLimit(unit="m")=4;
  input Real slant[64](each unit="m")=fill(-1,64) "Distance to the first surface along each beam, negative for no target";
  input Real gaussian[64]=zeros(64) "Independent normal deviates of unit variance";
  output Real beam[64,3] "Unit vectors in sensor forward, left, up coordinates; zone 1 is upper left";
  output Real distanceMm[64] "Integer millimetres, as in tofd";
  output Real zoneStatus[64] "5 for valid geometric return, 255 for no target";
  input Real rms=0 "Microphone RMS over a 512-sample frame at 16 kHz";
  input Real prior[5]={0.003,0,0,0,0} "Ambient floor, active frames, quiet frames, cooldown, audible hold";
  output Real next[5] "Detector state for the next microphone frame";
  output Real eventCode "0 none, 1 noise, 2 voice";
  function rangeFrame "One 8 by 8 scan from the simulator ray distances"
    input Real slant[64],gaussian[64],rangeLimit;
    output Real distanceMm[64],zoneStatus[64];
  algorithm
    for k in 1:64 loop
      zoneStatus[k]:=if slant[k]>=0 and slant[k]<=rangeLimit then 5 else 255;
      distanceMm[k]:=if zoneStatus[k]<6 then floor(1000*max(0.0,slant[k]+gaussian[k]*(0.003+0.020*slant[k]/rangeLimit))) else 0;
    end for;
  end rangeFrame;

  function listen "One 32 ms frame of the ambient sound sentry"
    input Real rms;
    input Real prior[5];
    output Real next[5];
    output Real eventCode;
  protected
    Real thresholdOn,thresholdOff,active,quiet,cooldown;
    Boolean ended,continuous;
  algorithm
    thresholdOn:=max(0.002,6*prior[1]);
    thresholdOff:=max(0.0012,3*prior[1]);
    cooldown:=max(0.0,prior[4]-1);
    active:=if prior[2]>0 then prior[2]+1 else if rms>thresholdOn and cooldown<=0 then 1 else 0;
    quiet:=if prior[2]>0 and rms<thresholdOff then prior[3]+1 else 0;
    continuous:=active>94;
    ended:=quiet>=3;
    next[1]:=if continuous then max(prior[1],rms*0.5) else if prior[2]<=0 then 0.995*prior[1]+0.005*rms else prior[1];
    next[2]:=if continuous or ended then 0 else active;
    next[3]:=if continuous or ended then 0 else quiet;
    next[4]:=if continuous or ended then 31 else cooldown;
    next[5]:=if rms>thresholdOff then 32 else max(0.0,prior[5]-1);
    eventCode:=if ended and not continuous then (if active-quiet<=12 then 1 else 2) else 0;
  end listen;
protected
  Real azimuth[8],elevation[8];
equation
  for i in 1:8 loop
    azimuth[i]=(4.5-i)*fieldOfView/8*3.141592653589793/180;
    elevation[i]=azimuth[i];
    for j in 1:8 loop
      beam[(i-1)*8+j,:]={cos(elevation[i])*cos(azimuth[j]),cos(elevation[i])*sin(azimuth[j]),sin(elevation[i])};
    end for;
  end for;
  (distanceMm,zoneStatus)=rangeFrame(slant,gaussian,rangeLimit);
  (next,eventCode)=listen(rms,prior);
  annotation(Documentation(info="<html><p>One geometric scan and one acoustic frame can be evaluated independently. The host supplies ray intersections, normal deviates and captured RMS. The sound sentry follows Pollen's noise/voice event detector for a microphone without head-petting input. An ideal ray scene cannot measure ambient infrared, surface reflectance, or multipath.</p></html>"));
end Perception;
