// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.UnitreeG1;
model Plant "Floating G1 with position-controlled joints at 200 Hz"
  parameter Real initialPosition[36] = Data.home;
  parameter Real initialVelocity[35] = zeros(35);
  parameter Boolean enableContact = true annotation(Evaluate=true);
  parameter Integer nObstacles(min=0)=0;
  input Real ground[66]=zeros(66);
  input Real boxes[nObstacles,7]=zeros(nObstacles,7);
  input Real target[29](each unit="rad") = Data.home[8:36];
  discrete output Real position[36](start=initialPosition,each fixed=true);
  discrete output Real velocity[35](start=initialVelocity,each fixed=true);
  output Integer contacts(start=0,fixed=true);
  discrete output Real gap(start=0,fixed=true) "Minimum gap before the last step, zero with contact disabled";
equation
  when sample(Data.stepSize,Data.stepSize) then
    (position,velocity,contacts,gap) =
      Dynamics.advance(pre(position),pre(velocity),target,enableContact,
        ground=ground,boxes=boxes);
  end when;
  annotation(experiment(StopTime=0.2,Interval=0.005));
end Plant;
