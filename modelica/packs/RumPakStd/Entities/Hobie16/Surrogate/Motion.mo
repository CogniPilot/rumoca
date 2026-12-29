within RumPakStd.Entities.Hobie16.Surrogate;
partial model Motion "The same sampled dynamics for every skipper, independent of the rig display"
  extends Rumoca.Marine.Sailing.SailingMotion;
  parameter Real launch[3]={3,-15,0} "East, north and yaw at launch";
  input Real field[11],seaState,contact[6] "Wind and water samples, sea preset and contact wrench in ENU";
  input Real enabled(min=0,max=1)=1;
protected
  final parameter Trained.Scaling scaling;
  final parameter Trained.Dynamics motion;
  Real controls[18];
  discrete Real sea[11](each start=0,each fixed=true),impact[6](each start=0,each fixed=true);
  discrete Real state[47](start=cat(1,launch,atRest,zeros(16)),each fixed=true);
equation
  east=state[1];
  north=state[2];
  heading=state[3];
  surge=state[4];
  sway=state[5];
  yawRate=state[6];
  vertical=state[7];
  rollRate=state[8];
  pitchRate=state[9];
  heave=state[10];
  heel=state[11];
  pitch=state[12];
  ve=cos(heading)*surge-sin(heading)*sway+field[3];
  vn=sin(heading)*surge+cos(heading)*sway+field[4];
  when sample(dt,dt) then
    state=if enabled>.5 then contactStep(pre(state),pre(sea),controls,pre(impact),scaling,motion)
      else pre(state);
  end when;
  when sample(0,dt) then
    sea=field;
    impact=contact;
  end when;
end Motion;
