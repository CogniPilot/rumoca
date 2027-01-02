within RumPakStd.Entities.Hobie16.Surrogate;
model Replay "Replay the measured world and controller ports against the learned flow"
  input Real weather[11]=zeros(11);
  input Real command[18]={0,0,0,.5,.5,.65,0,0,0,1,0,.2,.45,0,.55,0,0,.45};
  parameter Real position[3]={3,-15,0} "East, north, yaw from east";
  discrete output Real state[47](start=cat(1,position,atRest,zeros(16)),each fixed=true);
  discrete output Real geometry[350](each start=0,each fixed=true);
protected
  final parameter Trained.Scaling scaling;
  final parameter Trained.Dynamics motion;
  final parameter Trained.Geometry panels;
equation
  when sample(dt,dt) then
    state=advance(pre(state),weather,command,scaling,motion);
    geometry=decode(state[1:31],weather,command,scaling,panels);
  end when;
  annotation(Documentation(info="<html>
<p>The first sample occurs one interval after initialization. The model uses all 47 entries
for the next state and the first 31 for decoding the 350 geometry values. Save the state
together with the weather and command inputs to repeat an update.</p>
</html>"));
end Replay;
