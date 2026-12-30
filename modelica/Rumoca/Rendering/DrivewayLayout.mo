// SPDX-License-Identifier: Apache-2.0
within Rumoca.Rendering;
model DrivewayLayout "Paved driveway between a detected car and the back of a sidewalk"
  input Real alignment "Absolute cosine of angle between vehicle and approach";
  input Real length,distance,endpointMargin,homeDistance,pavedSamples,grade;
  output Real bumper,run,eligible,paved,drawDrive;
  model Home "Select nearby low-rise dwellings from the building envelope"
    input Real height,span;
    output Real eligible;
  equation
    eligible = noEvent(if height < 10.5 and span >= 5 and span < 23 then 1 else 0);
  end Home;
equation
  bumper = 0.5*length*alignment + 1.05*sqrt(max(0,1-alignment^2)) + 0.06;
  run = distance-bumper;
  eligible = noEvent(if alignment >= 0.92 and endpointMargin >= 1.75 and
    run >= 1.5 and run < 16 and homeDistance <= 15 then 1 else 0);
  paved = noEvent(if pavedSamples >= 6 then 1 else 0);
  drawDrive = noEvent(if grade < 0.18 then 1 else 0);
end DrivewayLayout;
