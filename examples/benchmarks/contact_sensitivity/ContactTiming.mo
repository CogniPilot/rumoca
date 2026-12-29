// SPDX-License-Identifier: Apache-2.0
within;
model ContactTiming "Time one batch of 20 ms contact or flight intervals on a CPU"
  import C = ContactSensitivity;

  function sampled "Update the contact mode at uniform ticks and differentiate the sampled path"
    input Real gap, speed;
    input Integer ticks;
    input Boolean reverse;
    input Real seed[4];
    output Real trace[4], gradient[2];
  protected
    Real h, state[2], inAir[2,2], bearing[2,2], touch, releaseTime;
    Boolean active, loaded, tape[ticks];
  algorithm
    h := C.period/ticks;
    state := {gap,speed};
    inAir := C.flight(h);
    bearing := C.loaded(h);
    active := false;
    touch := C.period;
    releaseTime := C.period;
    for j in 1:ticks loop
      loaded := state[1] <= 0 and -C.k*state[1] - C.b*state[2] > 0;
      if loaded and not active then
        touch := (j-1)*h;
      elseif active and not loaded then
        releaseTime := (j-1)*h;
      end if;
      active := loaded;
      tape[j] := active;
      state := if active then bearing*state else inAir*state;
    end for;
    trace := {state[1],state[2],touch,releaseTime};
    gradient := zeros(2);
    if reverse then
      gradient := seed[1:2];
      for j in ticks:-1:1 loop
        gradient := if tape[j] then transpose(bearing)*gradient else transpose(inAir)*gradient;
      end for;
    end if;
  end sampled;

  function exact "Independent solution of the force-zero condition and both loss derivatives"
    input Real gap, speed, seed[4];
    input Boolean contact, reverse;
    output Real expected[6];
  protected
    Real omega, duration, restitution, onTime, drift, timeSeed;
  algorithm
    if contact then
      omega := sqrt(C.k-(C.b/2)^2);
      duration := atan2(C.b*omega,C.b^2/2-C.k)/omega;
      restitution := exp(-C.b*duration/2);
      onTime := -gap/speed;
      drift := C.period-duration-C.b/C.k;
      timeSeed := seed[3]+seed[4];
      expected := {-restitution*(gap+speed*drift),-restitution*speed,onTime,onTime+duration,
        -restitution*seed[1]-timeSeed/speed,
        -restitution*(seed[1]*drift+seed[2])+timeSeed*gap/speed^2};
    else
      expected := {gap+speed*C.period,speed,C.period,C.period,seed[1],seed[1]*C.period+seed[2]};
    end if;
    if not reverse then
      expected[5:6] := zeros(2);
    end if;
  end exact;

  function checkSampled "Verify the discrete gradient on the same two perturbed branches"
    input Real gap, speed;
    input Integer ticks;
    input Real trace[4], seed[4], speedDerivative;
    output Boolean agrees;
  protected
    Real higher[4], lower[4];
    constant Real epsilon=1e-9;
  algorithm
    higher := sampled(gap+epsilon,speed,ticks,false,seed);
    lower := sampled(gap-epsilon,speed,ticks,false,seed);
    agrees := max(abs(higher[3:4]-trace[3:4])) < 1e-15 and
      max(abs(lower[3:4]-trace[3:4])) < 1e-15 and
      abs((higher[2]-lower[2])/(2*epsilon)-speedDerivative) < 1e-4;
  end checkSampled;

  function run "Accumulate a checksum over varying states to keep both gradient lanes live"
    input Integer count, ticks;
    input Boolean contact, localized, reverse, validate, maximum, speedOnly;
    input Boolean phaseSweep, boundary;
    output Real means[6];
  protected
    Integer bins;
    Real gap, speed, trace[4], gradient[2], seed[4], point[6];
  algorithm
    bins := div(count,3);
    assert(not phaseSweep or (validate and contact and not boundary and bins > 0 and 3*bins == count),
      "The phase sweep needs three equal groups of contact checks");
    assert(not boundary or (validate and contact and count == 1),
      "The release boundary is one untimed contact check");
    means := zeros(6);
    seed := if speedOnly then {0,1,0,0} else {1,0.01,0.2,-0.1};
    for i in 1:count loop
      if phaseSweep then
        // Vary touchdown phase independently of the three approach speeds.
        gap := 0.003 + 0.001*(mod(i-1,bins)+0.5)/bins;
        speed := -0.95 - 0.05*div(i-1,bins);
      elseif boundary then
        // Exact release just precedes a 100 microsecond grid boundary.
        gap := 0.00348214;
        speed := -1;
      else
        gap := (if contact then 0.003 else 0.030) + 0.001*(mod(i,101)+0.5)/101;
        speed := -0.95 - 0.001*mod(37*i,101);
      end if;
      if localized then
        trace := C.rollout(gap,speed);
        gradient := if reverse then C.pull(speed,trace,seed) else zeros(2);
      else
        (trace,gradient) := sampled(gap,speed,ticks,reverse,seed);
      end if;
      point := {trace[1],trace[2],trace[3],trace[4],gradient[1],gradient[2]};
      if validate then
        if speedOnly and not localized then
          assert(checkSampled(gap,speed,ticks,trace,seed,gradient[1]),
            "A fixed-grid slope must agree with a centered perturbation in the same branch");
        end if;
        point := abs(point-exact(gap,speed,seed,contact,reverse));
      end if;
      if maximum then
        for j in 1:6 loop
          means[j] := max(means[j],point[j]);
        end for;
      else
        means := means + point;
      end if;
    end for;
    if not maximum then
      means := means/count;
    end if;
  end run;

  parameter Integer count(min=1)=101;
  parameter Integer ticks(min=1)=4;
  parameter Boolean maximum=false "Take the largest absolute error instead of the mean";
  parameter Boolean speedOnly=false "Isolate the final speed gradient during validation";
  parameter Boolean contact=true, localized=true, reverse=true;
  parameter Boolean validate=false "Report mean absolute errors outside the timed batch";
  parameter Boolean phaseSweep=false "Cross gap midpoints with three fixed approach speeds";
  parameter Boolean boundary=false "Probe a release just before a sampled tick";
  parameter Real means[6](each fixed=false);
initial equation
  means = run(count,ticks,contact,localized,reverse,validate,maximum,speedOnly,phaseSweep,boundary);
end ContactTiming;
