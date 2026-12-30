// SPDX-License-Identifier: Apache-2.0
within;
partial model ContactGrid "Time event and grid methods on identical device batches"
  import C = ContactSensitivity;
  function eventStep
    input Real x[2], seed[4];
    output Real row[6];
  protected
    Real z[4], d[2];
  algorithm
    z := C.rollout(x[1],x[2]);
    d := C.pull(x[2],z,seed);
    row := cat(1,z,d);
  end eventStep;

  function screen "Complete the certified free flights before dispatching contact work"
    input Real x[2], seed[4];
    output Real row[7] "First entry requests the full event solve";
  protected
    Real z[4], d[2];
  algorithm
    if C.clearFlight(x[1],x[2]) then
      z := C.flightTrace(x[1],x[2]);
      d := C.pull(x[2],z,seed);
      row := cat(1,{0.0},z,d);
    else
      row := cat(1,{1.0},zeros(6));
    end if;
  end screen;

  function sampledStep
    input Real x[2], seed[4];
    input Integer steps;
    output Real row[6];
  protected
    Real z[4], d[2];
  algorithm
    (z,d) := ContactTiming.sampled(x[1],x[2],steps,true,seed);
    row := cat(1,z,d);
  end sampledStep;

  input Real state[2]={0.004,-1}, seed[4]={1,0.01,0.2,-0.1};
  parameter Integer steps;
  output Real eventTrace[6], gridTrace[6], screenedTrace[7];
equation
  eventTrace = eventStep(state,seed);
  screenedTrace = screen(state,seed);
  gridTrace = sampledStep(state,seed,steps);
end ContactGrid;
