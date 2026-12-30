within Rumoca.Marine.Sailing;
function samplePanelWater
  input Real samples[6],bounds[7],x;
  output Real elevation;
protected
  Real left,right,fraction;
algorithm
  elevation:=samples[1];
  for i in 1:5 loop
    left:=.5*(bounds[i]+bounds[i+1]);
    right:=.5*(bounds[i+1]+bounds[i+2]);
    fraction:=max(0,min(1,(x-left)/(right-left)));
    elevation:=elevation+fraction*(samples[i+1]-samples[i]);
  end for;
end samplePanelWater;
