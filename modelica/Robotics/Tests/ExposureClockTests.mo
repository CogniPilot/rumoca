within Robotics.Tests;
model ExposureClockTests "Fixed exposure cadence on a common 60 Hz scheduling grid"
  parameter Integer rates[3]={5,15,30};
  Robotics.Vision.Sensors.ExposureClock clocks[3](frameRate=rates);
equation
  when sample(1.0/60,1.0/60) then
    for i in 1:3 loop
      assert(clocks[i].frameCount==integer((time+1e-9)*rates[i]), "Frame count follows the selected exposure rate");
      assert(abs(clocks[i].nextExposureTime-(clocks[i].frameCount+1.0)/rates[i])<1e-9,
        "Next exposure time stays on the frame grid");
    end for;
  end when;
  annotation(experiment(StartTime=0,StopTime=2,Interval=1.0/60));
end ExposureClockTests;
