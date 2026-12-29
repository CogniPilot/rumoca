within RumPakStd.Entities.F16;
model CueSample "One-second cue and release sounds for the game"
  constant Real turn=6.283185307179586;
  output Real tracking "Quick intermittent acquisition buzz";
  output Real lock "Sustained confirmation";
  output Real incoming "Alternating interrupted warning";
  output Real chaff "A short mechanical burst and metallic rattle";
  output Real flares "A deeper thump with a rushing tail";
protected
  Real phase, pulse, call, switch;
  Real grain, noise, gate, clack, ripple, thump, rush;
equation
  phase=turn*time;
  pulse=min(1,max(0,0.65+2.2*sin(phase*13)));
  tracking=(0.18+0.82*pulse)*(0.36*sin(phase*883+0.9*sin(phase*13))
    +0.046*sin(phase*1766));
  lock=0.32*sin(phase*1042)+0.035*sin(phase*2084);
  call=min(1,max(0,1.5+3*sin(phase*2)));
  switch=0.5+0.5*min(1,max(-1,sin(phase*6)*5));
  incoming=call*0.44*(switch*sin(phase*665)+(1-switch)*sin(phase*1370));
  grain=sin(phase*1783.7+1.9*sin(phase*853.27));
  noise=sin(phase*4171.29+27*grain+7*sin(phase*2731.33));
  gate=min(1,350*time)*min(1,20*max(0,1-time));
  clack=exp(-42*time)+0.75*exp(-65*abs(time-0.073))
    +0.56*exp(-70*abs(time-0.143))+0.35*exp(-80*abs(time-0.237));
  ripple=0.66+0.34*sin(phase*23+sin(phase*7));
  chaff=gate*tanh(clack*(1.4*noise+1.13*sin(phase*385)+0.71*sin(phase*1580))
    +ripple*exp(-6.1*time)*(0.67*noise+0.36*sin(phase*2460+3*sin(phase*71))));
  thump=sin(phase*79+12*(1-exp(-time*48)))*exp(-15*time);
  rush=sin(phase*264+6*sin(phase*133)+9*sin(phase*79));
  flares=gate*tanh(1.8*thump+1.05*noise*exp(-22*time)
    +exp(-5.2*time)*(1-exp(-time*31))*(0.73*rush+0.65*noise));
  annotation(Documentation(info="<html><p>Original audio for a fictional game display. These sounds convey simulated state only.</p></html>"));
end CueSample;
