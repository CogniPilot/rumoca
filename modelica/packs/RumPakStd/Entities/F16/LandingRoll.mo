within RumPakStd.Entities.F16;
model LandingRoll "Ground speed at main gear contact and distance to the first stop"
  parameter Real initialClearance(unit="m")=0 "Initial CG height above the terrain";
  input Real speed(unit="m/s");
  input Real mainLoad(unit="N");
  input Real height(unit="m");
  discrete output Real touchdown(unit="m/s",start=0,fixed=true);
  output Real distance(unit="m",start=0,fixed=true);
protected
  constant Real clearHeight(unit="m")=8;
  discrete Integer phase(start=if initialClearance>clearHeight then 1 else 0,fixed=true) "Parked, airborne, rolling or stopped";
  Boolean departure=height>2.3 and mainLoad<100 and speed>20;
  Boolean clearOfRunway=height>clearHeight;
equation
  when {clearOfRunway,departure,mainLoad>500,speed<0.25} then
    phase=if clearOfRunway or (pre(phase)==0 and departure) then 1
      elseif pre(phase)==1 and mainLoad>500 then 2
      elseif pre(phase)==2 and speed<0.25 then 3 else pre(phase);
    touchdown=if phase==1 then 0 elseif pre(phase)==1 and phase==2 then speed
      else pre(touchdown);
  end when;
  der(distance)=if phase==2 then speed else 0;
  when clearOfRunway then
    reinit(distance,0);
  end when;
end LandingRoll;
