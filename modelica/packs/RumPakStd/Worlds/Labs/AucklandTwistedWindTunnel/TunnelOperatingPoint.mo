within RumPakStd.Worlds.Labs.AucklandTwistedWindTunnel;
model TunnelOperatingPoint "Lumped startup operating point for two identical fans at a common speed"
  parameter Real rho(unit="kg/m3")=1.225;
  parameter Real referencePressure(unit="Pa")=32.5;
  parameter Real nominalJetSpeed(unit="m/s")=8 "Reported open configuration at 720 rpm (Alzahrani et al.)";
  input Real previousRpm,previousJet,elapsed(unit="s");
  input Real fanMode(start=0) "1 selects fan affinity scaling, 0 prescribes uniform speed";
  parameter Real nominalRpm(unit="rev/min")=720 "Reported motor speed, assuming direct drive for sound and rotor display";
  output Real fanRpm(unit="rev/min");
  output Real bladePassFrequency(unit="Hz");
  input Real imposedSpeed(unit="m/s",start=7.28431359);
  output Real jetSpeed(unit="m/s");
  output Real dynamicPressure(unit="Pa");
  output Real referenceSpeed(unit="m/s");
  output Real diskFlowRate(unit="m3/s") "Volume flow per fan, assuming a uniform 7 by 3.5 metre jet";
equation
  referenceSpeed=sqrt(2*referencePressure/rho);
  fanRpm=if fanMode>0.5 then previousRpm+(nominalRpm*min(1,max(0,imposedSpeed)/nominalJetSpeed)-previousRpm)*
    (1-exp(-max(0,elapsed)/1.3)) else 0;
  jetSpeed=if fanMode>0.5 then previousJet+(nominalJetSpeed*fanRpm/nominalRpm-previousJet)*
    (1-exp(-max(0,elapsed)/1.8)) else max(0,imposedSpeed);
  bladePassFrequency=4*fanRpm/60;
  dynamicPressure=0.5*rho*jetSpeed^2;
  diskFlowRate=if fanMode>0.5 then jetSpeed*7*3.5/2 else 0;
end TunnelOperatingPoint;
