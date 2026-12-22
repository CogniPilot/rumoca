within RumPakStd.Entities.Humanoid.Microduck;
model MicrophoneTick
  input Real rms;
  discrete output Real next[5](start={0.003,0,0,0,0}, each fixed=true);
  discrete output Real eventCode(start=0);
equation
  when sample(0,0.032) then
    (next,eventCode)=Perception.listen(rms,pre(next));
  end when;
end MicrophoneTick;
