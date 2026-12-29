within RumPakStd.Entities.F16;
model Advisories "Illustrative cockpit calls from measured simulation values"
  parameter Real period(unit="s",min=1e-6)=0.1;
  input Real height(unit="m") "Clearance above the local surface";
  input Real climb(unit="m/s");
  input Real speed(unit="m/s");
  input Real mach;
  parameter Real gearLimit=300 "Simulated extended gear limit, KCAS";
  parameter Real cleanLimit=800 "Simulated clean airspeed limit, KCAS";
  parameter Real machLimit=2.05 "Simulated clean Mach limit";
  input Real alpha(unit="rad");
  input Real gear;
  input Real wheelLoad(unit="N");
  input Real fuel(unit="kg");
  input Real running;
  input Real hold;
  output Real gearSpeed;
  output Real machSpeed;
  output Integer call(start=0,fixed=true) "Current voice and HUD cue, larger numbers have priority";
protected
  Real feet=height/metresPerFoot;
  Real knots=speed*3600/1852;
  Boolean flying(start=false,fixed=true);
  Boolean landing(start=false,fixed=true);
  discrete Real lowSpeed(start=145,fixed=true);
  discrete Real armed(start=0,fixed=true);
  discrete Real altitudeUntil(start=-1,fixed=true);
  discrete Real slow(start=0,fixed=true);
  discrete Real fast(start=0,fixed=true);
  discrete Real gearFast(start=0,fixed=true);
  discrete Real machFast(start=0,fixed=true);
  discrete Real stalled(start=0,fixed=true);
  discrete Real holding(start=0,fixed=true);
  discrete Real disconnectUntil(start=-1,fixed=true);
  discrete Real reserveUntil(start=-1,fixed=true);
  discrete Real holdUntil(start=-1,fixed=true);
  Integer request;
equation
  gearSpeed=if call==5 and gearFast>0 then 1 else 0;
  machSpeed=if call==5 and gearFast<0.5 and machFast>0 then 1 else 0;
  when sample(period,period) then
    flying=wheelLoad<500 and feet>20;
    landing=gear>0.95;
    lowSpeed=if landing then 120 else 145;
    armed=if feet>600 then 1 elseif feet<=500 then 0 else pre(armed);
    altitudeUntil=if pre(armed)>0 and feet<=500 and flying then time+3 else pre(altitudeUntil);
    slow=if flying and knots<lowSpeed+8*pre(slow) then 1 else 0;
    fast=if flying and knots>cleanLimit-15*pre(fast) then 1 else 0;
    gearFast=if flying and gear>0.1 and knots>gearLimit-10*pre(gearFast) then 1 else 0;
    machFast=if flying and mach>machLimit-0.03*pre(machFast) then 1 else 0;
    stalled=if flying and alpha>(18-3*pre(stalled))*radiansPerDegree then 1 else 0;
    holding=hold;
    disconnectUntil=if pre(holding)>0 and hold<0.5 then time+3 else pre(disconnectUntil);
    reserveUntil=if running>0 and fuel<=1000*0.45359237 and pre(reserveUntil)<0
      then time+12 else pre(reserveUntil);
    call=if request>pre(call) or time>=pre(holdUntil) or pre(call)==5 then request else pre(call);
    holdUntil=if request>pre(call) or (request<>pre(call) and time>=pre(holdUntil))
      then time+2 else pre(holdUntil);
    request=if flying and feet<120 and climb<(if landing then -10 else -5) then 10
    elseif stalled>0 then 9
    elseif flying and feet<200 and climb<0 and not landing then 8
    elseif flying and feet<400 and gear<0.1 and knots<220 and climb< -1 then 7
    elseif flying and running<0.5 then 6
    elseif fast+gearFast+machFast>0 then 5
    elseif slow>0 then 4
    elseif flying and time<altitudeUntil then 3
    elseif time<disconnectUntil then 2
    elseif time<reserveUntil then 1 else 0;
  end when;
  annotation(Documentation(info="<html><p>These passive cues use example simulator thresholds and current measurements. They provide no aircraft control or trajectory prediction.</p></html>"));
end Advisories;
