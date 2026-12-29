within RumPakStd.Systems;
partial model PowerboatHelm "Drive a planing boat with a single throttle and a port-positive helm"
  extends RumPakStd.Systems.Sounding(
    system(lowerAnchor=lowerAnchor,throttleLever=throttleLever,helmLever=helmLever,bilgePump=bilgePump));
  input Real lowerAnchor(min=0,max=1)=0;
  input Real throttleLever(min=-1,max=1)=0 "Astern to ahead";
  input Real helmLever(min=-1,max=1)=0 "Starboard to port";
  input Real bilgePump(min=0,max=1)=0;
  output Real bilge=system.bilge,drain=system.drain;
  output Real speed(unit="m/s")=system.speed "Through-water surge speed";
  output Real rpm=system.rpm;
  output Real apparent(unit="m/s")=system.apparent;
  output Real engineRunning=system.engineRunning;
  output Real starterRemaining(unit="s")=system.starterRemaining;
  output Real fuel(unit="l")=system.fuel;
  output Real burn=system.burn;
  output Real wheelAngle(unit="rad")=system.wheelAngle;
  output Real lineOut(unit="m")=system.lineOut;
  output Real tension(unit="N")=system.tension;
  output Real embedment=system.embedment;
  output Real propellerWet=system.propellerWet;
  output Real sounding(unit="m")=system.depth;
  input Real searchlight=0,sternLights=0,sweep=0,aim=0,centerLamp=0;
  output Real searchPower=min(1,max(0,searchlight));
  output Real sternPower=min(1,max(0,sternLights));
  output Real lampYaw(unit="rad",start=0,fixed=true);
  output Real lampElevation(unit="rad",start=0,fixed=true);
equation
  der(lampYaw)=if centerLamp>.5 then -5*lampYaw else
    max(-1.4,min(1.4,sweep))*(if sweep*lampYaw>0 then min(1,10*max(0,2.9-abs(lampYaw))) else 1);
  der(lampElevation)=if centerLamp>.5 then -5*lampElevation else
    .58*aim*(if aim*lampElevation>0 then min(1,10*max(0,.67-abs(lampElevation))) else 1);
  annotation(Documentation(info="<html>
<p>Extend this scenario and redeclare <code>PlatformType</code> with the
boat's system. See the <a href=\"modelica://RumPakStd.Entities.BostonWhaler190.Cruise\">Boston Whaler</a>
for a single throttle or the <a href=\"modelica://RumPakStd.Entities.SeaRaySundancer320.Cruise\">Sea Ray</a>
for additional drive and trim controls.</p>
<p>Both levers start at zero. Positive <code>throttleLever</code> commands
ahead and negative commands astern. Positive <code>helmLever</code> turns
to port. Use <code>lowerAnchor</code> and <code>bilgePump</code> in the
range 0 to 1. The reported <code>speed</code> is surge through the water.</p>
<p><code>sounding</code> reports the boat's depth reading continuously.
Enable <code>sonar</code> for the separate sampled bottom lock and forward
echoes described in <a href=\"modelica://RumPakStd.Systems.Sounding\">Sounding</a>.</p>
<p>Use <code>sweep</code> and <code>aim</code> to move the searchlight.
Hold <code>centerLamp</code> above 0.5 to return both angles toward zero.</p>
</html>"));
end PowerboatHelm;
