within Robotics.Vision.Sensors;
block ExposureClock "Periodic exposure sequence on a fixed scheduling grid"
  parameter Integer schedulingRate(min=1)=60 "Frequency of the event grid in Hz";
  input Real frameRate(unit="Hz", min=0)=30 "Exposure frequency, held constant during a run";
  output Integer frameCount(start=0, fixed=true) "Completed exposures since simulation time zero";
  output Real nextExposureTime(unit="s") "Scheduled time of the next exposure";
protected
  parameter Real tickPeriod(unit="s")=1.0/schedulingRate;
  constant Real eventTolerance(unit="s")=1e-9 "Roundoff allowance at an event boundary";
  final parameter Real ratioTolerance=1e-9 "Roundoff allowance for an integral rate ratio";
  Real ticksPerExposure;
initial equation
  assert(frameRate>0 and frameRate<=schedulingRate, "Exposure rate must be positive and no greater than the scheduling rate");
  assert(abs(ticksPerExposure-floor(ticksPerExposure+0.5))<=ratioTolerance,
    "Exposure rate must divide the scheduling grid");
equation
  ticksPerExposure=schedulingRate/max(frameRate,1e-9);
  nextExposureTime=(frameCount+1)/frameRate;
  when sample(tickPeriod,tickPeriod) then
    frameCount=if time+eventTolerance >= (pre(frameCount)+1)/frameRate then pre(frameCount)+1 else pre(frameCount);
  end when;
  annotation(Documentation(info="<html><p>Set the frame rate at initialization and hold it constant during simulation. The rate must divide the scheduling frequency. The count starts at zero and the first exposure occurs after one frame period. Consecutive counts identify exposures even when an external sampler advances through several scheduling ticks at once.</p></html>"));
end ExposureClock;
