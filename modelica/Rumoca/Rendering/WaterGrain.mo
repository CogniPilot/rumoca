within Rumoca.Rendering;
model WaterGrain "Interpolated value noise for surface bubbles"
  input Real east,north;
  output Real amplitude;
protected
  ValueNoise grain(x=east,y=north,phaseX=.741,phaseY=4.531,gain=1821.18);
equation
  amplitude=grain.amplitude-.5;
end WaterGrain;
