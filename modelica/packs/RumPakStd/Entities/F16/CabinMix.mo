within RumPakStd.Entities.F16;
model CabinMix "Cockpit cuts and per-sample gains for effects heard by the pilot"
  record Cut "Interval on a lossless master, with cabin filtering in Hz"
    Real offset(unit="s", min=0);
    Real duration(unit="s", min=0);
    Real highPass(unit="Hz", min=0);
    Real lowPass(unit="Hz", min=0) "Zero for a direct recording";
  end Cut;

  parameter Cut hit(offset=0.193, duration=2.72, highPass=34, lowPass=0);
  parameter Cut launch(offset=1.57, duration=0.89, highPass=55, lowPass=1050);
  parameter Real silence(unit="s")=0.01 "Quiet tail after the release";
  output Real hitGain "Direct stereo hit";
  output Real launchGain "Outside launch through the canopy";
  output Real launchLowGain "Low frequency part of the launch";
protected
  Real envelope;
equation
  hitGain=1.28*min(1,max(0,(hit.duration-silence-time)/0.31));
  envelope=min(1,time/0.075)*min(1,max(0,(launch.duration-silence-time)/0.30));
  launchGain=0.37*envelope;
  launchLowGain=1.27*envelope;
end CabinMix;
