within RumPakStd.Tests;
model F16LandingRoll "Touchdown between display frames, a bounce, braking, and a second landing"
  Real elapsed = time - 1.013;
  Real speed = if time>6 then 20 else max(0,30-10*elapsed);
  Real height = if time<0.8 or (time>=5 and time<6) then 12
    elseif elapsed>=0.032 and time<1.25 then 3 else 2;
  Real load = if (elapsed>=0 and elapsed<0.032) or (time>=1.25 and time<5) or time>=6.3 then 1000 else 0;
  RumPakStd.Entities.F16.LandingRoll roll(initialClearance=12,speed=speed,height=height,mainLoad=load);
  RumPakStd.Entities.F16.LandingRoll shortHop(initialClearance=2,speed=27,
    height=if time>=0.5 and time<0.8 then 3 else 2,
    mainLoad=if time<0.5 or time>=1 then 1000 else 0);
equation
  when time >= 2.013 then
    assert(abs(shortHop.touchdown-27)<0.01 and abs(shortHop.distance-27*1.013)<0.02,
      "Arm the first landing on a low departure from the runway");
    assert(abs(roll.touchdown-30)<0.01 and abs(roll.distance-25)<0.02,
      "Record the first wheel contact, including a brief bounce");
  end when;
  when time >= 4.6 then
    assert(abs(roll.distance-45)<0.02,"Hold the distance after braking");
  end when;
  when time >= 5.6 then
    assert(abs(roll.distance)<1e-6 and abs(roll.touchdown)<1e-6,"Reset on the next flight");
  end when;
  when time >= 6.8 then
    assert(abs(roll.touchdown-20)<0.01 and abs(roll.distance-10)<0.02,
      "Measure the next rollout from its own touchdown");
  end when;
  annotation(experiment(StopTime=7,Interval=0.01));
end F16LandingRoll;
