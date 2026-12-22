within RumPakStd.Entities.Humanoid.Microduck;
model SingalongTick
  input Real pitchEnergy[60];
  input Real rms;
  discrete output Real chroma[12](each start=0, each fixed=true);
  discrete output Real tonic(start=0),minor(start=0),confidence(start=0),correlation(start=0),voicing[4](each start=0),level(start=0);
equation
  when sample(0,0.032) then
    (chroma,tonic,minor,confidence,correlation,voicing,level)=Singalong.analyse(pitchEnergy,pre(chroma),0.032,rms);
  end when;
end SingalongTick;
