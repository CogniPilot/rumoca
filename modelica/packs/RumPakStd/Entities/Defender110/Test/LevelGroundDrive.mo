within RumPakStd.Entities.Defender110.Test;
model LevelGroundDrive "Pull away, turn right, brake to a stop and reverse on level ground"
  RumPakStd.Entities.Defender110.System system(
    drive=if time<6 or time>=14 then 1 else 0,
    steering=if time>=3 and time<6 then 1 else 0,
    brake=if time>=6 and time<14 then 1 else 0,
    reverseRequest=if time>=12 then 1 else 0);
  RumPakStd.Entities.Defender110.System bottomed(
    initialState={0,0,0,0,0,0,-.1,0,0,0,0,0,0,0,0,0,0,0,0,0,0});
  inner Rumoca.Simulation.Robotics.UniformWorld world(floorHeight=0) "Level, dry ground with still air";
  Real east(unit="m")=system.plant.chassisENU[1];
  Real north(unit="m")=system.plant.chassisENU[2];
  Real heading(unit="rad")=system.plant.attitude[1] "Clockwise from north";
  Real speed(unit="m/s")=system.plant.state[4] "Negative in reverse";
  Real forward[3]=Rumoca.LieGroups.SO3.Quat.rotate(system.rendered.pose.q,{1,0,0});
  Real axleForward[4]={sum(forward .* Rumoca.LieGroups.SO3.Quat.rotate(
    system.rendered.linkPose[k,4:7],{0,1,0})) for k in 1:4};
equation
  // Each check falls between two plant steps, just before the commands change.
  when time>=.99 then
    assert(system.engineStarts==1 and bottomed.engineStarts==1,"Each engine starts once");
    assert(system.tireSqueal==0,"Pulling away in a straight line keeps the tires quiet");
    assert(bottomed.suspensionBottomOuts==1,"A compression into the bump stops produces one event");
  end when;
  when time>=2.99 then
    assert(north>15 and speed>10,"Full accelerator pulls away: more than 15 m and 10 m/s after three seconds");
    assert(east==0 and heading==0,"Centered steering holds the vehicle straight north");
  end when;
  when time>=5.99 then
    assert(system.plant.tireSlipSpeed>.6 and max(abs(system.plant.tireSlipAngle))>.02,
      "Hard cornering creates measurable tread slip and lateral slip angle");
    assert(system.tireSqueal>.2,"Sustained hard cornering produces tire squeal");
    assert(heading>1.5 and east>30,"Right steering turns the vehicle clockwise, toward the east");
    assert(min(axleForward[1:2])>.01,"The rendered front wheels point into the right turn");
    assert(max(abs(axleForward[3:4]))<1e-6,"The rear wheels stay aligned with the chassis");
  end when;
  when time>=11.99 then
    assert(speed==0,"Full brake stops the vehicle and holds it");
    assert(system.plant.tireSlipSpeed==0,"Parking brake pressure alone creates no tread slip");
    assert(system.tireSqueal==0,"Tire squeal decays to silence after stopping");
    assert(system.engineStarts==1 and bottomed.suspensionBottomOuts==1,
      "Retained event counters do not emit repeated starts or impacts");
    assert(system.plant.gear>0,"The vehicle stays in a forward gear until reverse is requested");
  end when;
  when time>=17.99 then
    assert(system.plant.gear<0 and speed<-4.9,"Reverse is selected from rest and the vehicle backs up");
    assert(speed>=-5,"Reverse stays under its 5 m/s limit");
    assert(min(system.plant.wheelNormal)>3000,"All four wheels carry load on level ground");
    assert(abs(system.plant.chassisENU[3])<1e-3,"The chassis stays at ride height on level ground");
  end when;
  annotation(experiment(StopTime=18.5));
end LevelGroundDrive;
